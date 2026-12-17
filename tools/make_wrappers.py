"""Write src/talib.f90: functions in the style of Python's talib wrapper over the
TA-Lib interface: sma(close, timeperiod=20) returns an array as long as its input,
NaN (0 for integer outputs) where TA-Lib gives no value. Functions of several outputs
are subroutines with allocatable outputs. Optional parameters left out take TA-Lib's
defaults. Names that are Fortran intrinsics (max, sqrt, ...) get the suffix _ta.
"""
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from meta import all_meta  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
INTRINSIC = {'max', 'min', 'sum', 'sqrt', 'exp', 'log10', 'floor', 'sin', 'cos', 'tan', 'asin',
             'acos', 'atan', 'sinh', 'cosh', 'tanh', 'abs', 'mod', 'log', 'ceiling', 'nint', 'int',
             'real', 'merge', 'size'}
INPUT_NAME = {'inOpen': 'open', 'inHigh': 'high', 'inLow': 'low', 'inClose': 'close',
              'inVolume': 'volume', 'inReal': 'real', 'inReal0': 'real0', 'inReal1': 'real1',
              'inPeriods': 'periods'}


def fname(name):
    n = name.lower()
    return n + '_ta' if n in INTRINSIC else n


def wrap(line, width=110):
    out = []
    while len(line) > width:
        cut = line.rfind(', ', 0, width) + 2
        out.append(line[:cut].rstrip() + ' &')
        line = '   ' + line[cut:]
    out.append(line)
    return out


def wrapper(f):
    name = fname(f['name'])
    ins = [INPUT_NAME[n] for n, _ in f['inputs']]
    opts = [o['cname'][5:].lower() for o in f['opts']]
    opts = [x + '_value' if x == name or x in INTRINSIC or x in ('n', 'beg', 'nb', 'ret') else x
            for x in opts]
    taken = {name, *ins, *opts}
    outs = []
    for n, kind in f['outputs']:
        o = n[3:].lower() if n.startswith('out') else n.lower()
        while o in taken or o in INTRINSIC or o in ('out', 'n', 'beg', 'nb', 'ret'):
            o += '_out'
        taken.add(o)
        outs.append((o, kind))
    single = len(outs) == 1
    lines = [f'!> {f["desc"]} ({f["group"]}): TA_{f["name"]}']
    if single:
        o, kind = outs[0]
        head = f'function {name}({", ".join(ins + opts)}) result(out)'
    else:
        head = f'subroutine {name}({", ".join(ins + [o for o, _ in outs] + opts)})'
    lines += wrap(head)
    for x in ins:
        lines.append(f'   real(dp), intent(in) :: {x}(:)')
    if single:
        o, kind = outs[0]
        lines.append(f'   {"real(dp)" if kind == "dbl" else "integer"} :: out(size({ins[0]}))')
    else:
        for o, kind in outs:
            lines.append(f'   {"real(dp)" if kind == "dbl" else "integer"}, allocatable, intent(out) :: {o}(:)')
    for x, o in zip(opts, f['opts']):
        t = 'real(dp)' if o['kind'] == 'dbl' else 'integer'
        lines.append(f'   {t}, intent(in), optional :: {x}')
    tmps = []
    for k, (o, kind) in enumerate(outs):
        t = 'real(dp)' if kind == 'dbl' else 'integer'
        lines.append(f'   {t}, allocatable :: t{k}(:)')
        tmps.append(f't{k}')
    lines.append('   integer :: n, beg, nb, ret')
    pvals = []
    for x, o in zip(opts, f['opts']):
        t = 'real(dp)' if o['kind'] == 'dbl' else 'integer'
        lines.append(f'   {t} :: p_{x}')
        pvals.append(f'p_{x}')
    lines.append(f'   n = size({ins[0]})')
    for x in ins[1:]:
        lines.append(f'   if (size({x}) /= n) error stop \'{name}: inputs of different lengths\'')
    for x, o in zip(opts, f['opts']):
        dflt = 'TA_REAL_DEFAULT' if o['kind'] == 'dbl' else 'TA_INTEGER_DEFAULT'
        lines.append(f'   p_{x} = {dflt}')
        lines.append(f'   if (present({x})) p_{x} = {x}')
    for k, (o, kind) in enumerate(outs):
        lines.append(f'   allocate (t{k}(0:max(n, 1) - 1))')
        target = 'out' if single else o
        if not single:
            lines.append(f'   allocate ({o}(n))')
        lines.append(f'   {target} = {"nan_value()" if kind == "dbl" else "0"}')
    lines.append('   if (n == 0) return')
    call = f'   ret = TA_{f["name"]}(0, n - 1, {", ".join(ins + pvals)}, beg, nb, {", ".join(tmps)})'
    lines += wrap(call)
    lines.append(f'   if (ret /= TA_SUCCESS) call ta_fail(\'{name}\', ret)')
    for k, (o, kind) in enumerate(outs):
        target = 'out' if single else o
        lines.append(f'   if (nb > 0) {target}(beg + 1:beg + nb) = t{k}(0:nb - 1)')
    lines.append(f'end {"function" if single else "subroutine"} {name}')
    return name, lines


def main():
    metas = all_meta()
    names, body = [], []
    for f in metas:
        n, lines = wrapper(f)
        names.append(n)
        body += [''] + lines
    head = ['!> Functions of ta-lib-fortran in the style of Python\'s talib (written by',
            '!> tools/make_wrappers.py): arrays as long as their inputs (from 1), NaN (or 0 for',
            '!> integer outputs) before the first value, optional parameters with TA-Lib\'s',
            '!> defaults, and an error stop if TA-Lib reports an error. Functions of several',
            '!> outputs are subroutines with the outputs after the inputs. Names that are',
            '!> Fortran intrinsics get the suffix _ta (max_ta, sqrt_ta, ...).',
            'module talib', 'use ta_lib', 'use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan',
            'implicit none', 'private']
    pub = 'public :: ' + ', '.join(names)
    head += wrap(pub, 100)
    head += ['', 'contains', '',
             '!> a quiet NaN',
             'pure real(dp) function nan_value()',
             '   nan_value = ieee_value(0.0_dp, ieee_quiet_nan)',
             'end function nan_value', '',
             '!> stop with TA-Lib\'s error code',
             'subroutine ta_fail(name, ret)',
             '   character(len=*), intent(in) :: name',
             '   integer, intent(in) :: ret',
             '   character(len=16) :: code',
             '   write (code, \'(i0)\') ret',
             '   error stop name//\': TA-Lib error \'//trim(code)//\' (2: bad parameter)\'',
             'end subroutine ta_fail']
    text = '\n'.join(head + body + ['', 'end module talib', ''])
    open(os.path.join(HERE, '..', 'src', 'talib.f90'), 'w', newline='\n').write(text)
    print(len(names), 'wrappers')


if __name__ == '__main__':
    main()
