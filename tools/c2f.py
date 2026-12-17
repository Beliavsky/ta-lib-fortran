"""Translate TA-Lib's generated C functions to Fortran.

The double-precision function of src/ta_func/ta_<NAME>.c, its lookback function and
static helpers are taken with TA-Lib's macros expanded (extract.py), parsed with
pycparser and written as a Fortran module ta_func_<name> (lower case). The Fortran
keeps TA-Lib's interface: arrays from 0, the TA_RetCode result, outBegIdx and
outNBElement. Parentheses follow the C expression tree, so floating-point
operations happen in the same order, and fma is ieee_fma: results are bit for bit.

Usage: python tools/c2f.py NAME [NAME ...]   (or ALL); writes src/funcs/ta_<name>.f90
"""
import os
import re
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from extract import extract, all_names  # noqa: E402
from pycparser import c_parser, c_ast  # noqa: E402

PRELUDE = '''typedef int TA_RetCode; typedef int TA_MAType; typedef unsigned long size_t;
typedef int TA_FuncUnstId; typedef int TA_Compatibility; typedef long long int64_t;
typedef unsigned int uint32_t; typedef int int32_t; typedef unsigned long long uint64_t;
typedef int TA_CandleSettingType; typedef int TA_RangeType; typedef int TA_EMAVariation;
'''
HERE = os.path.dirname(os.path.abspath(__file__))
OUTDIR = os.path.join(HERE, '..', 'src', 'funcs')

INT_TYPES = {'int', 'unsigned', 'signed', 'short', 'char', 'long', 'size_t', 'TA_RetCode',
             'TA_MAType', 'TA_FuncUnstId', 'TA_Compatibility', 'TA_CandleSettingType',
             'TA_RangeType', 'TA_EMAVariation', 'uint32_t', 'int32_t', '_Bool'}
I64_TYPES = {'int64_t', 'uint64_t'}

MATH1 = {'sqrt': 'sqrt', 'log': 'log', 'log10': 'log10', 'exp': 'exp', 'sin': 'sin', 'cos': 'cos',
         'tan': 'tan', 'atan': 'atan', 'asin': 'asin', 'acos': 'acos', 'sinh': 'sinh',
         'cosh': 'cosh', 'tanh': 'tanh', 'fabs': 'abs', 'ceil': 'c_ceil', 'floor': 'c_floor'}


class ConvertError(Exception):
    pass


class Var:
    def __init__(self, name, kind, rank=0, param=False, scalar_ptr=False, alloc=False,
                 dims=None, init_list=None, const=False):
        self.name = name          # Fortran name
        self.kind = kind          # 'int', 'i64', 'dbl', 'flt'
        self.rank = rank
        self.param = param
        self.scalar_ptr = scalar_ptr
        self.alloc = alloc
        self.dims = dims or []    # C dimensions (Fortran text) of local arrays
        self.init_list = init_list
        self.const = const
        self.written = False


def base_type(node):
    """the C type names of a declaration's type, and its pointer/array depth"""
    depth = 0
    dims = []
    while not isinstance(node, c_ast.TypeDecl):
        if isinstance(node, c_ast.PtrDecl):
            depth += 1
            node = node.type
        elif isinstance(node, c_ast.ArrayDecl):
            depth += 1
            dims.append(node.dim)
            node = node.type
        elif isinstance(node, c_ast.FuncDecl):
            node = node.type
        else:
            raise ConvertError(f'type {type(node).__name__}')
    t = node.type
    if isinstance(t, c_ast.IdentifierType):
        names = t.names
    elif isinstance(t, c_ast.Struct):
        names = ['struct ' + (t.name or '')]
    else:
        raise ConvertError(f'type {type(t).__name__}')
    return names, depth, dims


def kind_of(names):
    s = set(names)
    if 'double' in s:
        return 'dbl'
    if 'float' in s:
        return 'flt'
    if s & I64_TYPES or names.count('long') >= 2:
        return 'i64'
    if s <= INT_TYPES:
        return 'int'
    if s == {'void'}:
        return 'void'
    raise ConvertError(f'C type {names}')


FTYPE = {'int': 'integer', 'i64': 'integer(int64)', 'dbl': 'real(dp)', 'flt': 'real(sp)',
         'bool': 'logical'}


class Func:
    """the translation of one C function"""

    def __init__(self, conv, fdef):
        self.conv = conv
        self.fdef = fdef
        self.cname = fdef.decl.name
        self.vars = {}            # C name -> Var
        self.fnames = set()       # Fortran names in use (lower case)
        self.lines = []
        self.indent = 1
        self.loops = []           # stack: ('loop', continue_lines) or ('switch', None)
        self.need_cond = False
        self.need_ignore = False
        self.result = None

    # ------------------------------------------------------------ names
    def fname_for(self, cname):
        base = cname if not cname.startswith('_') else 'u' + cname
        low = base.lower()
        reserved = {'merge', 'abs', 'sqrt', 'exp', 'log', 'log10', 'sin', 'cos', 'tan', 'atan',
                    'asin', 'acos', 'sinh', 'cosh', 'tanh', 'real', 'int', 'mod', 'min', 'max',
                    'iand', 'ior', 'ieor', 'allocated', 'size', 'present', 'huge', 'dp', 'sp',
                    'int64', 'ta_ret', 'ta_cond', 'ta_ignore', 'c_ceil', 'c_floor', 'ieee_fma',
                    'ta_globals', 'kind', 'len', 'sum', 'index', 'exit', 'cycle', 'stop', 'nint',
                    'sign', 'floor', 'ceiling', 'aint', 'shiftl', 'shifta'}
        reserved |= {n.lower() for n in self.conv.known_funcs}
        n = low
        k = 1
        while n in self.fnames or n in reserved:
            k += 1
            n = f'{low}_{k}'
        self.fnames.add(n)
        return base if n == low else f'{base}_{k}'

    def declare(self, decl, param=False):
        names, depth, dims = base_type(decl.type)
        kind = kind_of(names)
        cname = decl.name
        if cname in self.vars:
            v = self.vars[cname]
            if v.kind == kind and v.rank == (0 if (param and cname in SCALAR_OUT) else depth):
                return v
            # a redeclaration in another block with another type
            cname_new = cname + '__2'
            raise ConvertError(f'redeclared {cname} ({cname_new})')
        fname = self.fname_for(cname)
        if param:
            if depth == 1 and (cname in SCALAR_OUT or isinstance(decl.type, c_ast.PtrDecl)
                               and cname.startswith('out') and cname in SCALAR_OUT):
                v = Var(fname, kind, 0, param=True, scalar_ptr=True)
            elif depth == 1 and isinstance(decl.type, c_ast.PtrDecl) and \
                    self.scalar_ptr_param(cname):
                v = Var(fname, kind, 0, param=True, scalar_ptr=True)
            else:
                v = Var(fname, kind, depth, param=True)
        else:
            fdims = []
            alloc = False
            if dims and all(d is not None for d in dims):
                fdims = [self.expr(d)[0] for d in dims]
            elif depth > 0 and not dims:
                alloc = True      # a pointer: an allocatable array (malloc)
            elif dims:
                # size from the initializer list
                if isinstance(decl.init, c_ast.InitList):
                    fdims = [str(len(decl.init.exprs))]
                else:
                    raise ConvertError(f'array {cname} without size')
            v = Var(fname, kind, depth, alloc=alloc, dims=fdims)
            if 'const' in (decl.quals or []) and isinstance(decl.init, c_ast.InitList):
                v.const = True
        self.vars[cname] = v
        return v

    def scalar_ptr_param(self, cname):
        """a pointer parameter used as *p (an output scalar)"""
        found = [False]

        class V(c_ast.NodeVisitor):
            def visit_UnaryOp(self, node):
                if node.op == '*' and isinstance(node.expr, c_ast.ID) and node.expr.name == cname:
                    found[0] = True
                self.generic_visit(node)

        V().visit(self.fdef.body)
        return found[0]

    # ------------------------------------------------------------ output
    def emit(self, text):
        self.lines.append('   ' * self.indent + text)

    # ------------------------------------------------------------ expressions
    def to_bool(self, e):
        text, k = e
        if k == 'bool':
            return text
        if k in ('int', 'i64'):
            return f'({text} /= 0)'
        return f'({text} /= 0.0_dp)'

    def to_num(self, e):
        text, k = e
        if k == 'bool':
            return (f'merge(1, 0, {text})', 'int')
        return e

    def to_dbl(self, e):
        text, k = self.to_num(e)
        if k in ('int', 'i64', 'flt'):
            return (f'real({text}, dp)', 'dbl')
        return (text, k)

    def lvalue(self, node, pre, post):
        if isinstance(node, c_ast.ID):
            v = self.var(node.name)
            v.written = True
            return v.name, v.kind
        if isinstance(node, c_ast.ArrayRef):
            return self.expr(node, pre, post)
        if isinstance(node, c_ast.UnaryOp) and node.op == '*' and isinstance(node.expr, c_ast.ID):
            v = self.var(node.expr.name)
            v.written = True
            return v.name, v.kind
        if isinstance(node, c_ast.StructRef):
            return self.expr(node, pre, post)
        raise ConvertError(f'lvalue {type(node).__name__}')

    def local_addr(self, node):
        """the local array of &local[0] (or of a plain array name), else None"""
        if isinstance(node, c_ast.UnaryOp) and node.op == '&' and \
                isinstance(node.expr, c_ast.ArrayRef) and isinstance(node.expr.name, c_ast.ID) and \
                isinstance(node.expr.subscript, c_ast.Constant) and node.expr.subscript.value == '0':
            v = self.vars.get(node.expr.name.name)
            if v is not None and v.dims and not v.param:
                return v
        return None

    def point_to_local(self, v, local):
        """p = &local[0]: p (allocatable) gets the size of the local array"""
        v.alloc = True
        n = ' * '.join(f'({d})' for d in local.dims)
        return [f'if (allocated({v.name})) deallocate ({v.name})', f'allocate ({v.name}(0:{n} - 1))']

    def var(self, cname):
        if cname not in self.vars:
            raise ConvertError(f'unknown variable {cname}')
        return self.vars[cname]

    def expr(self, node, pre=None, post=None):
        """(Fortran text, kind) of a C expression; side effects go to pre and post"""
        if pre is None:
            pre, post = [], []
            r = self.expr(node, pre, post)
            if pre or post:
                raise ConvertError('side effects in a pure expression')
            return r
        m = getattr(self, 'x_' + type(node).__name__, None)
        if m is None:
            raise ConvertError(f'expression {type(node).__name__}')
        return m(node, pre, post)

    def x_ID(self, node, pre, post):
        if node.name in self.vars:
            v = self.vars[node.name]
            return v.name, v.kind
        if node.name in ('NULL',):
            raise ConvertError('NULL')
        self.conv.constants.add(node.name)
        return node.name, 'int'

    def x_Constant(self, node, pre, post):
        v = node.value
        if node.type in ('int', 'unsigned int', 'long int', 'long long int', 'unsigned long int',
                         'unsigned long long int', 'long', 'unsigned long'):
            s = v.rstrip('uUlL')
            n = int(s, 16) if s.lower().startswith('0x') else int(s, 8) if (
                len(s) > 1 and s.startswith('0')) else int(s)
            if n > 2147483647:
                return f'{n}_int64', 'i64'
            if n == 2147483647 and node.value.lower() == '0x7fffffff':
                return 'huge(0)', 'int'
            return str(n), 'int'
        if node.type in ('double', 'float', 'long double'):
            s = v
            kind = 'dbl'
            if s[-1] in 'fF':
                s = s[:-1]
                kind = 'flt'
            elif s[-1] in 'lL':
                s = s[:-1]
            if '.' not in s and 'e' not in s.lower():
                s += '.0'
            if s.startswith('.'):
                s = '0' + s
            s = s.replace('E', 'e')
            if kind == 'flt':
                return f'real({s}_sp, dp)', 'dbl'
            return f'{s}_dp', 'dbl'
        if node.type == 'char':
            return str(ord(eval(v))), 'int'
        raise ConvertError(f'constant {node.type} {v}')

    def x_ArrayRef(self, node, pre, post):
        idx = []
        n = node
        while isinstance(n, c_ast.ArrayRef):
            idx.append(n.subscript)
            n = n.name
        idx.reverse()
        if isinstance(n, c_ast.ID):
            v = self.var(n.name)
            subs = [self.to_num(self.expr(i, pre, post))[0] for i in idx]
            return f'{v.name}({", ".join(subs)})', v.kind
        if isinstance(n, c_ast.StructRef):
            base, k = self.expr(n, pre, post)
            subs = [self.to_num(self.expr(i, pre, post))[0] for i in idx]
            return f'{base}({", ".join(subs)})', k
        raise ConvertError('array reference')

    def x_StructRef(self, node, pre, post):
        # TA_Globals->field and TA_Globals->candleSettings[k].field
        if isinstance(node.name, c_ast.ID) and node.name.name == 'TA_Globals':
            f = node.field.name
            return f'TA_Globals%{f}', ('int' if f != 'factor' else 'dbl')
        base, _ = self.expr(node.name, pre, post)
        f = node.field.name
        return f'{base}%{f}', ('dbl' if f == 'factor' else 'int')

    def x_Cast(self, node, pre, post):
        names, depth, _ = base_type(node.to_type.type)
        e = self.expr(node.expr, pre, post)
        if depth:
            return e
        k = kind_of(names)
        if k == 'dbl':
            return self.to_dbl(e)
        if k == 'flt':
            t, _ = self.to_dbl(e)
            return f'real(real({t}, sp), dp)', 'dbl'
        if k in ('int', 'i64'):
            t, ek = self.to_num(e)
            if ek in ('dbl', 'flt'):
                return (f'int({t})' if k == 'int' else f'int({t}, int64)'), k
            if ek == 'i64' and k == 'int':
                return f'int({t})', 'int'
            if ek == 'int' and k == 'i64':
                return f'int({t}, int64)', 'i64'
            return t, ek
        if k == 'void':
            return e
        raise ConvertError('cast')

    def x_UnaryOp(self, node, pre, post):
        op = node.op
        if op in ('p++', 'p--', '++', '--'):
            name, k = self.lvalue(node.expr, pre, post)
            stmt = f'{name} = {name} {"+" if "+" in op else "-"} 1'
            if op.startswith('p'):
                post.append(stmt)
            else:
                pre.append(stmt)
            return name, k
        if op == '-':
            t, k = self.to_num(self.expr(node.expr, pre, post))
            return f'(-{t})', k
        if op == '+':
            return self.expr(node.expr, pre, post)
        if op == '!':
            if isinstance(node.expr, c_ast.ID) and node.expr.name in self.vars:
                v = self.vars[node.expr.name]
                if v.alloc:
                    return f'(.not. allocated({v.name}))', 'bool'
                if v.rank or v.scalar_ptr:
                    return '.false.', 'bool'
            e = self.expr(node.expr, pre, post)
            return f'(.not. {self.to_bool(e)})', 'bool'
        if op == '*':
            if isinstance(node.expr, c_ast.ID):
                v = self.var(node.expr.name)
                return v.name, v.kind
            raise ConvertError('dereference')
        if op == '&':
            raise ConvertError('address of an expression')
        if op == 'sizeof':
            raise ConvertError('sizeof')
        if op == '~':
            t, k = self.to_num(self.expr(node.expr, pre, post))
            return f'not({t})', k
        raise ConvertError(f'unary {op}')

    PREC = {'.or.': 1, '.and.': 2, 'rel': 4, '+': 5, '-': 5, '*': 6, '/': 6}

    def x_BinaryOp(self, node, pre, post):
        op = node.op
        if op in ('==', '!=') and (self.local_addr(node.right) or self.local_addr(node.left)):
            ptr = node.left if self.local_addr(node.right) else node.right
            v = self.var(ptr.name)
            return (f'allocated({v.name})' if op == '!=' else f'(.not. allocated({v.name}))'), 'bool'
        if op == '/' and isinstance(node.left, c_ast.UnaryOp) and node.left.op == 'sizeof' and \
                isinstance(node.right, c_ast.UnaryOp) and node.right.op == 'sizeof' and \
                isinstance(node.left.expr, c_ast.ID):
            v = self.var(node.left.expr.name)
            return '(' + ' * '.join(f'({d})' for d in v.dims) + ')', 'int'
        left = self.expr(node.left, pre, post)
        right = self.expr(node.right, pre, post)
        if op in ('&&', '||'):
            a, b = self.to_bool(left), self.to_bool(right)
            if op == '||':
                if a == '.false.':
                    return b, 'bool'
                if b == '.false.':
                    return a, 'bool'
            else:
                if a == '.true.':
                    return b, 'bool'
                if b == '.true.':
                    return a, 'bool'
            f = '.and.' if op == '&&' else '.or.'
            return f'({a} {f} {b})', 'bool'
        def uncast(x):
            while isinstance(x, c_ast.Cast):
                x = x.expr
            return x
        if op in ('==', '!=') and all(isinstance(uncast(x), c_ast.ID) and uncast(x).name in self.vars
                                      and self.vars[uncast(x).name].rank
                                      for x in (node.left, node.right)):
            # two arrays are the same buffer: never, in Fortran
            return ('.false.' if op == '==' else '.true.'), 'bool'
        if op in ('==', '!='):
            # an array pointer compared with NULL
            for a, b in ((node.left, node.right), (node.right, node.left)):
                a, b = uncast(a), uncast(b)
                if isinstance(a, c_ast.ID) and a.name in self.vars and self.vars[a.name].rank and \
                        isinstance(b, c_ast.Constant) and b.value == '0':
                    v = self.vars[a.name]
                    if v.alloc:
                        return (f'(.not. allocated({v.name}))' if op == '==' else
                                f'allocated({v.name})'), 'bool'
                    return ('.false.' if op == '==' else '.true.'), 'bool'
        if op in ('<', '>', '<=', '>=', '==', '!='):
            lt, lk = self.to_num(left)
            rt, rk = self.to_num(right)
            fop = {'==': '==', '!=': '/='}.get(op, op)
            return f'({lt} {fop} {rt})', 'bool'
        if op in ('&', '|', '^'):
            if left[1] == 'bool' and right[1] == 'bool':
                f = {'&': '.and.', '|': '.or.', '^': '.neqv.'}[op]
                return f'({left[0]} {f} {right[0]})', 'bool'
            lt, lk = self.to_num(left)
            rt, rk = self.to_num(right)
            f = {'&': 'iand', '|': 'ior', '^': 'ieor'}[op]
            return f'{f}({lt}, {rt})', 'int'
        if op in ('<<', '>>'):
            lt, lk = self.to_num(left)
            rt, rk = self.to_num(right)
            return (f'shiftl({lt}, {rt})' if op == '<<' else f'shifta({lt}, {rt})'), lk
        lt, lk = self.to_num(left)
        rt, rk = self.to_num(right)
        if op == '%':
            return f'mod({lt}, {rt})', lk
        if op in ('+', '-', '*', '/'):
            if 'dbl' in (lk, rk):
                k = 'dbl'
            elif 'flt' in (lk, rk):
                k = 'flt'
            elif 'i64' in (lk, rk):
                k = 'i64'
            else:
                k = 'int'
            if rt.startswith('-') or rt.startswith('(-'):
                rt = f'({rt})' if not rt.startswith('(') else rt
            return f'({lt} {op} {rt})', k
        raise ConvertError(f'binary {op}')

    def x_TernaryOp(self, node, pre, post):
        c = self.to_bool(self.expr(node.cond, pre, post))
        tpre, tpost, fpre, fpost = [], [], [], []
        a = self.to_num(self.expr(node.iftrue, tpre, tpost))
        b = self.to_num(self.expr(node.iffalse, fpre, fpost))
        if tpre or tpost or fpre or fpost:
            raise ConvertError('side effects in a ternary branch')
        if a[1] != b[1]:
            if 'dbl' in (a[1], b[1]):
                a, b = self.to_dbl(a), self.to_dbl(b)
            else:
                a = (a[0] if a[1] == 'i64' else f'int({a[0]}, int64)', 'i64')
                b = (b[0] if b[1] == 'i64' else f'int({b[0]}, int64)', 'i64')
        return f'merge({a[0]}, {b[0]}, {c})', a[1]

    def x_FuncCall(self, node, pre, post):
        name = node.name.name if isinstance(node.name, c_ast.ID) else None
        args = node.args.exprs if node.args else []
        if name in MATH1:
            a = self.to_dbl(self.expr(args[0], pre, post))
            return f'{MATH1[name]}({a[0]})', 'dbl'
        if name == 'fma':
            a = [self.to_dbl(self.expr(x, pre, post))[0] for x in args]
            return f'ieee_fma({a[0]}, {a[1]}, {a[2]})', 'dbl'
        if name == 'pow':
            a = [self.to_dbl(self.expr(x, pre, post))[0] for x in args]
            return f'({a[0]} ** {a[1]})', 'dbl'
        if name in ('isfinite', 'isnan', 'isinf'):
            a = self.to_dbl(self.expr(args[0], pre, post))[0]
            f = {'isfinite': 'ieee_is_finite', 'isnan': 'ieee_is_nan',
                 'isinf': 'c_isinf'}[name]
            return f'{f}({a})', 'bool'
        if name == '__builtin_expect':
            return self.expr(args[0], pre, post)
        if name in ('fmin', 'fmax'):
            a = [self.to_dbl(self.expr(x, pre, post))[0] for x in args]
            return f'c_{name}({a[0]}, {a[1]})', 'dbl'
        if name in self.conv.known_funcs:
            self.conv.calls.add(name)
            fargs = [self.call_arg(x, pre, post) for x in args]
            fargs = self.protect_aliases(args, fargs)
            k = self.conv.known_funcs[name]
            return f'{name}({", ".join(fargs)})', k
        raise ConvertError(f'call {name}')

    def call_arg(self, node, pre, post):
        # &x -> x, &a[k] -> a(k:), a + k -> a(k:), arrays by name
        if isinstance(node, c_ast.UnaryOp) and node.op == '&':
            e = node.expr
            if isinstance(e, c_ast.ID):
                return self.var(e.name).name
            if isinstance(e, c_ast.ArrayRef) and isinstance(e.name, c_ast.ID):
                v = self.var(e.name.name)
                k = self.to_num(self.expr(e.subscript, pre, post))[0]
                return f'{v.name}({k}:)'
            raise ConvertError('address argument')
        if isinstance(node, c_ast.BinaryOp) and node.op == '+' and isinstance(node.left, c_ast.ID) \
                and node.left.name in self.vars and self.vars[node.left.name].rank > 0:
            v = self.vars[node.left.name]
            k = self.to_num(self.expr(node.right, pre, post))[0]
            return f'{v.name}({k}:)'
        if isinstance(node, c_ast.ID) and node.name in self.vars:
            return self.vars[node.name].name
        if isinstance(node, c_ast.ID) and node.name == 'NULL':
            raise ConvertError('NULL argument')
        return self.to_num(self.expr(node, pre, post))[0]

    def protect_aliases(self, cargs, fargs):
        """an input array also passed as an output is passed as a copy"""
        def base(a):
            return re.match(r'\w+', a).group(0).lower() if re.match(r'\w+', a) else None
        bases = [base(a) for a in fargs]
        out = list(fargs)
        for i, a in enumerate(fargs):
            b = bases[i]
            if b and bases.count(b) > 1 and b in {v.name.lower() for v in self.vars.values()
                                                  if v.rank > 0}:
                # copy all but the last use (the output, which comes last)
                last = max(j for j, x in enumerate(bases) if x == b)
                if i != last:
                    out[i] = f'({a})' if not a.endswith(':)') else f'({a})'
        return out

    def x_Assignment(self, node, pre, post):
        self.assign(node, pre, post, inner=True)
        name, k = self.lvalue(node.lvalue, [], [])
        return name, k

    def x_ExprList(self, node, pre, post):
        for e in node.exprs[:-1]:
            self.stmt_expr(e, pre)
        return self.expr(node.exprs[-1], pre, post)

    # ------------------------------------------------------------ statements
    def assign(self, node, pre, post, inner=False):
        local = self.local_addr(node.rvalue)
        if local is not None and isinstance(node.lvalue, c_ast.ID) and node.op == '=':
            pre.extend(self.point_to_local(self.var(node.lvalue.name), local))
            return
        lpre, lpost = [], []
        target, tk = self.lvalue(node.lvalue, lpre, lpost)
        rhs = self.expr(node.rvalue, pre, post)
        if node.op != '=':
            bop = node.op[:-1]
            cur = (target, tk)
            rt, rk = self.to_num(rhs)
            if bop in ('+', '-', '*', '/'):
                k = 'dbl' if 'dbl' in (tk, rk) else tk
                if rt.startswith('-'):
                    rt = f'({rt})'
                rhs = (f'({target} {bop} {rt})', k)
            elif bop == '%':
                rhs = (f'mod({target}, {rt})', tk)
            elif bop in ('&', '|', '^'):
                f = {'&': 'iand', '|': 'ior', '^': 'ieor'}[bop]
                rhs = (f'{f}({target}, {rt})', tk)
            else:
                raise ConvertError(f'assignment {node.op}')
            del cur
        rt, rk = self.to_num(rhs)
        if tk in ('int', 'i64') and rk == 'dbl':
            rt = f'int({rt})' if tk == 'int' else f'int({rt}, int64)'
        elif tk == 'flt' and rk == 'dbl':
            rt = f'real({rt}, sp)'
        pre.extend(lpre)
        pre.append(f'{target} = {rt}')
        pre.extend(lpost)

    def stmt_expr(self, node, out):
        """the statements of an expression statement, appended to out"""
        pre, post = [], []
        if isinstance(node, c_ast.Assignment):
            self.assign(node, pre, post)
            out.extend(pre)
            out.extend(post)
            return
        if isinstance(node, c_ast.UnaryOp) and node.op in ('p++', 'p--', '++', '--'):
            name, _ = self.lvalue(node.expr, pre, post)
            out.extend(pre)
            out.append(f'{name} = {name} {"+" if "+" in node.op else "-"} 1')
            out.extend(post)
            return
        if isinstance(node, c_ast.FuncCall):
            name = node.name.name
            args = node.args.exprs if node.args else []
            if name == 'free':
                v = self.var(args[0].name)
                out.append(f'if (allocated({v.name})) deallocate ({v.name})')
                return
            if name in ('memmove', 'memcpy'):
                out.append(self.memcopy(args))
                return
            t, _ = self.expr(node, pre, post)
            out.extend(pre)
            self.need_ignore = True
            out.append(f'ta_ignore = {t}')
            out.extend(post)
            return
        if isinstance(node, c_ast.ExprList):
            for e in node.exprs:
                self.stmt_expr(e, out)
            return
        if isinstance(node, c_ast.Cast):
            self.stmt_expr(node.expr, out)
            return
        if isinstance(node, (c_ast.ID, c_ast.Constant)):
            return
        raise ConvertError(f'statement expression {type(node).__name__}')

    def count_of(self, node):
        """the element count of a byte count n * sizeof(T)"""
        if isinstance(node, c_ast.BinaryOp) and node.op == '*':
            if isinstance(node.right, c_ast.UnaryOp) and node.right.op == 'sizeof':
                return node.left
            if isinstance(node.left, c_ast.UnaryOp) and node.left.op == 'sizeof':
                return node.right
        if isinstance(node, c_ast.Cast):
            return self.count_of(node.expr)
        raise ConvertError('byte count')

    def array_at(self, node):
        """(Fortran array name, start index text) of a C pointer expression"""
        if isinstance(node, c_ast.ID):
            return self.var(node.name).name, '0'
        if isinstance(node, c_ast.UnaryOp) and node.op == '&' and isinstance(node.expr, c_ast.ArrayRef):
            return self.var(node.expr.name.name).name, self.to_num(self.expr(node.expr.subscript))[0]
        if isinstance(node, c_ast.BinaryOp) and node.op == '+' and isinstance(node.left, c_ast.ID):
            return self.var(node.left.name).name, self.to_num(self.expr(node.right))[0]
        if isinstance(node, c_ast.Cast):
            return self.array_at(node.expr)
        raise ConvertError('array pointer')

    def memcopy(self, args):
        d, di = self.array_at(args[0])
        s, si = self.array_at(args[1])
        n = self.to_num(self.expr(self.count_of(args[2])))[0]
        return f'{d}({di}:{di} + {n} - 1) = {s}({si}:{si} + {n} - 1)'

    def malloc(self, node):
        """target = (T*)malloc(bytes): allocate; returns the statements"""
        target = node.lvalue
        call = node.rvalue
        while isinstance(call, c_ast.Cast):
            call = call.expr
        v = self.var(target.name)
        n = self.to_num(self.expr(self.count_of(call.args.exprs[0])))[0]
        v.alloc = True
        return [f'if (allocated({v.name})) deallocate ({v.name})',
                f'allocate ({v.name}(0:{n} - 1))']

    def is_malloc(self, node):
        if not isinstance(node, c_ast.Assignment) or node.op != '=':
            return False
        r = node.rvalue
        while isinstance(r, c_ast.Cast):
            r = r.expr
        return isinstance(r, c_ast.FuncCall) and isinstance(r.name, c_ast.ID) and \
            r.name.name in ('malloc', 'calloc')

    def block(self, node):
        if node is None:
            return
        if isinstance(node, c_ast.Compound):
            for item in node.block_items or []:
                self.stmt(item)
        else:
            self.stmt(node)

    def stmt(self, node):
        m = getattr(self, 's_' + type(node).__name__, None)
        if m is None:
            raise ConvertError(f'statement {type(node).__name__}')
        m(node)

    def s_Compound(self, node):
        self.block(node)

    def s_Pragma(self, node):
        pass

    def s_EmptyStatement(self, node):
        pass

    def s_Decl(self, node):
        v = self.declare(node)
        if node.init is not None:
            if isinstance(node.init, c_ast.InitList):
                vals = [self.to_num(self.expr(e)) for e in node.init.exprs]
                vals = [self.to_dbl(x)[0] if v.kind == 'dbl' else x[0] for x in vals]
                if v.const:
                    v.init_list = vals
                else:
                    self.emit(f'{v.name} = [{", ".join(vals)}]')
                return
            local = self.local_addr(node.init)
            if local is not None and v.rank:
                for st in self.point_to_local(v, local):
                    self.emit(st)
                return
            fake = c_ast.Assignment('=', c_ast.ID(node.name), node.init)
            self.s_Assignment(fake)

    def s_Assignment(self, node):
        if self.is_malloc(node):
            for s in self.malloc(node):
                self.emit(s)
            return
        out = []
        self.stmt_expr(node, out)
        for s in out:
            self.emit(s)

    def s_UnaryOp(self, node):
        out = []
        self.stmt_expr(node, out)
        for s in out:
            self.emit(s)

    s_FuncCall = s_UnaryOp
    s_ExprList = s_UnaryOp
    s_Cast = s_UnaryOp
    s_ID = s_UnaryOp
    s_Constant = s_UnaryOp

    def cond(self, node):
        """(statements before, condition text, statements after) of a condition"""
        pre, post = [], []
        c = self.to_bool(self.expr(node, pre, post))
        return pre, c, post

    def s_If(self, node, chained=False):
        pre, c, post = self.cond(node.cond)
        if c == '.false.' and not pre and not post:
            if node.iffalse is not None:
                self.block(node.iffalse)
            return
        if pre or post:
            self.need_cond = True
            for s in pre:
                self.emit(s)
            self.emit(f'ta_cond = {c}')
            for s in post:
                self.emit(s)
            c = 'ta_cond'
        self.emit(f'if ({c}) then')
        self.indent += 1
        self.block(node.iftrue)
        self.indent -= 1
        if node.iffalse is not None:
            f = node.iffalse
            if isinstance(f, c_ast.If):
                p2, c2, q2 = self.cond(f.cond)
                if not p2 and not q2:
                    self.emit(f'else if ({c2}) then')
                    self.indent += 1
                    self.block(f.iftrue)
                    self.indent -= 1
                    if f.iffalse is not None:
                        rest = c_ast.If(c_ast.Constant('int', '0'), None, f.iffalse)
                        # emit the remaining else part
                        self._else(f.iffalse)
                    self.emit('end if')
                    return
            self.emit('else')
            self.indent += 1
            self.block(f)
            self.indent -= 1
        self.emit('end if')

    def _else(self, f):
        if isinstance(f, c_ast.If):
            p2, c2, q2 = self.cond(f.cond)
            if not p2 and not q2:
                self.emit(f'else if ({c2}) then')
                self.indent += 1
                self.block(f.iftrue)
                self.indent -= 1
                if f.iffalse is not None:
                    self._else(f.iffalse)
                return
        self.emit('else')
        self.indent += 1
        self.block(f)
        self.indent -= 1

    def loop_head(self, cond):
        """the condition test at the top of a general loop"""
        if cond is None:
            return
        pre, c, post = self.cond(cond)
        if pre or post:
            self.need_cond = True
            for s in pre:
                self.emit(s)
            self.emit(f'ta_cond = {c}')
            for s in post:
                self.emit(s)
            self.emit('if (.not. ta_cond) exit')
        else:
            self.emit(f'if (.not. {c}) exit')

    def s_While(self, node):
        pre, c, post = self.cond(node.cond)
        if not pre and not post:
            self.emit(f'do while ({c})')
            self.indent += 1
            self.loops.append(('loop', []))
            self.block(node.stmt)
            self.loops.pop()
            self.indent -= 1
            self.emit('end do')
            return
        self.emit('do')
        self.indent += 1
        self.loop_head(node.cond)
        self.loops.append(('loop', []))
        self.block(node.stmt)
        self.loops.pop()
        self.indent -= 1
        self.emit('end do')

    def s_DoWhile(self, node):
        # do { } while(0) of macros is a plain block
        if isinstance(node.cond, c_ast.Constant) and node.cond.value == '0' and \
                not self.has(node.stmt, (c_ast.Break, c_ast.Continue)):
            self.block(node.stmt)
            return
        self.emit('do')
        self.indent += 1
        saved = self.lines
        self.lines = []
        ind = self.indent
        self.loop_head(node.cond)
        tail = [l.strip() for l in self.lines]
        self.lines = saved
        self.loops.append(('loop', tail))
        self.block(node.stmt)
        self.loops.pop()
        for t in tail:
            self.emit(t)
        del ind
        self.indent -= 1
        self.emit('end do')

    def has(self, node, types, stop_at_loops=True):
        found = [False]

        class V(c_ast.NodeVisitor):
            def generic_visit(self, n):
                if isinstance(n, types):
                    found[0] = True
                    return
                if stop_at_loops and isinstance(n, (c_ast.While, c_ast.For, c_ast.DoWhile,
                                                    c_ast.Switch)):
                    return
                for c in n:
                    self.visit(c)

        if node is not None:
            for c in node:
                V().visit(c)
            if isinstance(node, types):
                found[0] = True
        return found[0]

    def modified(self, node, cnames):
        """whether any of the C variables is assigned or incremented in node"""
        found = [False]

        class V(c_ast.NodeVisitor):
            def visit_Assignment(self, n):
                if isinstance(n.lvalue, c_ast.ID) and n.lvalue.name in cnames:
                    found[0] = True
                self.generic_visit(n)

            def visit_UnaryOp(self, n):
                if n.op in ('p++', 'p--', '++', '--', '&') and isinstance(n.expr, c_ast.ID) and \
                        n.expr.name in cnames:
                    found[0] = True
                self.generic_visit(n)

        if node is not None:
            V().visit(node)
        return found[0]

    def ids(self, node):
        out = set()

        class V(c_ast.NodeVisitor):
            def visit_ID(self, n):
                out.add(n.name)

            def visit_FuncCall(self, n):
                out.add('__call__')
                self.generic_visit(n)

        V().visit(node)
        return out

    def canonical_for(self, node):
        """DO-loop form of for(i = a; i < b; i++) if i and b do not change in the body"""
        init, cond, nxt = node.init, node.cond, node.next
        if not (isinstance(init, c_ast.Assignment) and init.op == '=' and
                isinstance(init.lvalue, c_ast.ID)):
            if isinstance(init, c_ast.DeclList) and len(init.decls) == 1 and init.decls[0].init:
                pass
            else:
                return None
        if isinstance(init, c_ast.DeclList):
            return None
        i = init.lvalue.name
        if i not in self.vars or self.vars[i].kind != 'int' or self.vars[i].rank:
            return None
        if not (isinstance(cond, c_ast.BinaryOp) and cond.op in ('<', '<=', '>', '>=') and
                isinstance(cond.left, c_ast.ID) and cond.left.name == i):
            return None
        step = None
        if isinstance(nxt, c_ast.UnaryOp) and isinstance(nxt.expr, c_ast.ID) and nxt.expr.name == i:
            step = 1 if '+' in nxt.op else -1
        elif isinstance(nxt, c_ast.Assignment) and isinstance(nxt.lvalue, c_ast.ID) and \
                nxt.lvalue.name == i and nxt.op in ('+=', '-=') and isinstance(nxt.rvalue, c_ast.Constant):
            step = int(nxt.rvalue.value) * (1 if nxt.op == '+=' else -1)
        if step is None:
            return None
        if (step > 0) != (cond.op in ('<', '<=')):
            return None
        bound_ids = self.ids(cond.right)
        if '__call__' in bound_ids:
            return None
        if self.modified(node.stmt, {i} | bound_ids) or self.modified(init.rvalue, {i}):
            return None
        if self.modified(cond.right, bound_ids):
            return None
        a = self.to_num(self.expr(init.rvalue))[0]
        b = self.to_num(self.expr(cond.right))[0]
        if cond.op == '<':
            b = f'{b} - 1'
        elif cond.op == '>':
            b = f'{b} + 1'
        v = self.vars[i]
        return f'do {v.name} = {a}, {b}' + (f', {step}' if step != 1 else '')

    def s_For(self, node):
        head = self.canonical_for(node)
        if head:
            self.emit(head)
            self.indent += 1
            self.loops.append(('loop', []))
            self.block(node.stmt)
            self.loops.pop()
            self.indent -= 1
            self.emit('end do')
            return
        if node.init is not None:
            if isinstance(node.init, c_ast.DeclList):
                for d in node.init.decls:
                    self.s_Decl(d)
            else:
                out = []
                self.stmt_expr(node.init, out)
                for s in out:
                    self.emit(s)
        nxt = []
        if node.next is not None:
            self.stmt_expr(node.next, nxt)
        self.emit('do')
        self.indent += 1
        self.loop_head(node.cond)
        self.loops.append(('loop', nxt))
        self.block(node.stmt)
        self.loops.pop()
        for s in nxt:
            self.emit(s)
        self.indent -= 1
        self.emit('end do')

    def s_Break(self, node):
        if self.loops and self.loops[-1][0] == 'switch':
            raise ConvertError('break inside a switch case')
        self.emit('exit')

    def s_Continue(self, node):
        kind, tail = next(x for x in reversed(self.loops) if x[0] == 'loop')
        for s in tail:
            self.emit(s)
        self.emit('cycle')

    def s_Return(self, node):
        if node.expr is not None:
            pre, post = [], []
            t, k = self.to_num(self.expr(node.expr, pre, post))
            for s in pre + post:
                self.emit(s)
            if self.result_kind == 'int' and k == 'dbl':
                t = f'int({t})'
            self.emit(f'ta_ret = {t}')
        self.emit('return')

    def s_Switch(self, node):
        c = self.to_num(self.expr(node.cond))[0]
        self.emit(f'select case ({c})')
        items = node.stmt.block_items or []
        self.loops.append(('switch', None))
        for item in items:
            labels = []
            body = []
            cur = item
            while isinstance(cur, (c_ast.Case, c_ast.Default)):
                labels.append(cur)
                if cur.stmts and len(cur.stmts) == 1 and isinstance(cur.stmts[0], (c_ast.Case, c_ast.Default)):
                    cur = cur.stmts[0]
                    continue
                body = cur.stmts or []
                break
            if isinstance(labels[0], c_ast.Default):
                self.emit('case default')
            else:
                vals = [self.to_num(self.expr(l.expr))[0] for l in labels]
                self.emit(f'case ({", ".join(vals)})')
            self.indent += 1
            if body and isinstance(body[-1], c_ast.Break):
                body = body[:-1]
            elif body and not isinstance(body[-1], c_ast.Return):
                raise ConvertError('switch fall-through')
            for s in body:
                self.stmt(s)
            self.indent -= 1
        self.loops.pop()
        self.emit('end select')

    # ------------------------------------------------------------ the function
    def convert(self):
        decl = self.fdef.decl
        names, depth, _ = base_type(decl.type.type)
        self.result_kind = kind_of(names)
        params = decl.type.args.params if decl.type.args else []
        pvars = []
        for p in params:
            if isinstance(p, c_ast.Typename):      # (void)
                continue
            pvars.append((p, self.declare(p, param=True)))
        self.block(self.fdef.body)
        body = self.lines
        # header and declarations
        lines = []
        fname = self.cname
        args = ', '.join(v.name for _, v in pvars)
        if self.result_kind == 'void':
            raise ConvertError('void function')
        lines.append(f'{FTYPE[self.result_kind]} function {fname}({args}) result(ta_ret)')
        for p, v in pvars:
            t = FTYPE[v.kind]
            if v.scalar_ptr:
                lines.append(f'   {t}, intent(inout) :: {v.name}')
            elif v.rank == 0:
                lines.append(f'   {t}, value :: {v.name}')
            else:
                is_const = 'const' in (p.type.type.quals if hasattr(p.type.type, 'quals') and
                                       p.type.type.quals else []) or \
                    (hasattr(p.type, 'type') and 'const' in (getattr(p.type.type, 'quals', []) or []))
                intent = 'in' if (is_const or not v.written and p.name.startswith('in')) else 'inout'
                if v.written and intent == 'in':
                    intent = 'inout'
                lines.append(f'   {t}, intent({intent}) :: {v.name}(0:)')
        for cname, v in self.vars.items():
            if v.param:
                continue
            t = FTYPE[v.kind]
            if v.alloc:
                lines.append(f'   {t}, allocatable :: {v.name}(:)')
            elif v.rank:
                dims = ', '.join(f'0:{d} - 1' for d in v.dims)
                if v.const and v.init_list is not None:
                    lines.append(f'   {t}, parameter :: {v.name}({dims}) = [{", ".join(v.init_list)}]')
                else:
                    lines.append(f'   {t} :: {v.name}({dims})')
            else:
                lines.append(f'   {t} :: {v.name}')
        if self.need_cond:
            lines.append('   logical :: ta_cond')
        if self.need_ignore:
            lines.append('   integer :: ta_ignore')
        lines.append('   ta_ret = 0')
        lines.extend(body)
        lines.append(f'end function {fname}')
        return lines


SCALAR_OUT = {'outBegIdx', 'outNBElement'}


class Converter:
    def __init__(self, known_funcs):
        from meta import xml_info
        self.xml = xml_info()
        self.known_funcs = known_funcs   # C function name -> result kind
        self.constants = set()
        self.calls = set()

    def convert(self, name):
        src = extract(name)
        ast = c_parser.CParser().parse(PRELUDE + src)
        funcs = [e for e in ast.ext if isinstance(e, c_ast.FuncDef)]
        self.calls = set()
        own = {f.decl.name for f in funcs}
        for f in funcs:
            if f.decl.name not in self.known_funcs:
                names, _, _ = base_type(f.decl.type.type)
                self.known_funcs[f.decl.name] = kind_of(names)
        out = []
        for f in funcs:
            out.append('')
            out.extend(Func(self, f).convert())
        deps = sorted({c for c in self.calls if c not in own})
        mods = sorted({dep_module(c) for c in deps})
        mod = f'ta_func_{name.lower()}'
        info = self.xml.get(name, {})
        head = [f'!> {info.get("desc", name)} ({info.get("group", "")}): TA-Lib\'s TA_{name},'
                if info else f'!> TA-Lib\'s TA_{name},',
                f'!> translated from its C source (src/ta_func/ta_{name}.c,',
                '!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.',
                f'module {mod}',
                'use ta_common', 'use ta_defs']
        head += [f'use {m}' for m in mods if m != mod]
        head += ['implicit none', 'private']
        publics = [f.decl.name for f in funcs if f.decl.name.startswith('TA_')]
        head.append('public :: ' + ', '.join(publics))
        head.append('')
        head.append('contains')
        out = [tidy(x) for x in out]
        text = '\n'.join(head + out + ['', f'end module {mod}', ''])
        text = text.replace('((-huge(0)) - 1)', 'TA_INTEGER_DEFAULT')
        return wrap(text), deps


def strip_outer(t):
    """t without one pair of parentheses enclosing all of it"""
    while t.startswith('(') and t.endswith(')'):
        depth = 0
        for i, ch in enumerate(t):
            if ch == '(':
                depth += 1
            elif ch == ')':
                depth -= 1
                if depth == 0 and i < len(t) - 1:
                    return t
        t = t[1:-1]
    return t


def tidy(line):
    s = line.lstrip()
    ind = line[:len(line) - len(s)]
    for head in ('if (', 'else if (', 'do while ('):
        if s.startswith(head):
            tail = ') then' if s.endswith(') then') else (') exit' if s.endswith(') exit') else ')')
            if s.endswith(tail):
                inner = s[len(head):len(s) - len(tail)]
                if inner.startswith('(') and strip_outer(inner) != inner:
                    return ind + head + strip_outer(inner) + tail
            return line
    m = re.match(r'([\w%()]+(?:\([^=]*\))? = )(.*)$', s)
    if m and not s.startswith(('if ', 'do ', 'allocate')):
        return ind + m.group(1) + strip_outer(m.group(2))
    return line


def dep_module(cname):
    m = re.match(r'TA_(\w+?)(_Lookback)?$', cname)
    return f'ta_func_{m.group(1).lower()}'


def wrap(text, width=130):
    """continue long lines with & (free form allows 132 characters)"""
    out = []
    for line in text.split('\n'):
        if len(line) <= width or line.lstrip().startswith('!'):
            out.append(line)
            continue
        indent = len(line) - len(line.lstrip())
        cur = line
        first = True
        while len(cur) > width:
            cut = cut_point(cur, width)
            out.append(cur[:cut] + ' &')
            cur = ' ' * (indent + 3) + cur[cut:].lstrip()
            first = False
        out.append(cur)
        del first
    return '\n'.join(out)


def cut_point(s, width):
    """a break before an operator or after a comma, outside string literals"""
    best = None
    for i in range(min(len(s), width) - 1, 20, -1):
        if s[i] in ', ' and s[i - 1] not in '(':
            best = i + 1
            break
    return best or width


def known_functions():
    """all TA_ functions (and lookbacks) with their result kinds"""
    k = {}
    for n in all_names():
        k[f'TA_{n}'] = 'int'
        k[f'TA_{n}_Lookback'] = 'int'
    return k


def main():
    names = sys.argv[1:]
    if names == ['ALL']:
        names = all_names()
    conv = Converter(known_functions())
    os.makedirs(OUTDIR, exist_ok=True)
    fails = []
    for n in names:
        try:
            text, deps = conv.convert(n)
        except ConvertError as e:
            fails.append((n, str(e)))
            continue
        with open(os.path.join(OUTDIR, f'ta_{n.lower()}.f90'), 'w', newline='\n') as f:
            f.write(text)
    if sys.argv[1:] == ['ALL']:
        mods = '\n'.join(f'use ta_func_{n.lower()}' for n in names)
        with open(os.path.join(HERE, '..', 'src', 'ta_lib.f90'), 'w', newline='\n') as f:
            f.write('!> ta-lib-fortran: a translation of TA-Lib (https://github.com/TA-Lib/ta-lib, Copyright (c)\n'
                    '!> 1999-2027 Mario Fortier, BSD-3-Clause) to Fortran. `use ta_lib` gives all of\n'
                    '!> TA-Lib\'s functions (TA_<NAME> and TA_<NAME>_Lookback), constants and settings.\n'
                    '!> Written by tools/c2f.py.\n'
                    f'module ta_lib\nuse ta_defs\nuse ta_common\n{mods}\nimplicit none\npublic\n'
                    'end module ta_lib\n')
    print(len(names) - len(fails), 'converted,', len(fails), 'failed')
    for n, e in fails:
        print('FAIL', n, e)


if __name__ == '__main__':
    main()
