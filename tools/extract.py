"""Extract the double-precision functions of a generated TA-Lib C file, with macros
expanded by gcc's preprocessor, as text pycparser can parse."""
import os
import re
import subprocess
import sys
import tempfile

TALIB = os.environ.get('TALIB', r'c:\c\public_domain\github\ta-lib')
STRIP = ['TA_FMA_MULTIVERSION', 'TA_LIB_API', 'TA_NOINLINE', 'TA_FMA_STEP_INLINE', 'TA_COLD']


def functions(text):
    """the top-level function definitions: (name, text)"""
    out = []
    i = 0
    pat = re.compile(r'^[A-Za-z_][^;{}#]*?\b(\w+)\s*\(([^;{}]*?)\)\s*\{', re.M | re.S)
    while True:
        m = pat.search(text, i)
        if not m:
            break
        depth = 0
        j = m.end() - 1
        while True:
            c = text[j]
            if c == '{':
                depth += 1
            elif c == '}':
                depth -= 1
                if depth == 0:
                    break
            j += 1
        out.append((m.group(1), text[m.start():j + 1]))
        i = j + 1
    return out


def extract(name):
    path = os.path.join(TALIB, 'src', 'ta_func', f'ta_{name}.c')
    text = open(path, encoding='utf-8', errors='replace').read()
    funcs = functions(text)
    want = [f'TA_{name}_Lookback', f'TA_{name}']
    # static helpers defined before the lookback (e.g. *_auto_offset) come first
    helpers = [t for n, t in funcs if t.lstrip().startswith('static') and n not in want
               and 'Stream' not in t.split('{')[0] and 'Impl' not in n]
    body = '\n\n'.join(helpers + [t for n, t in funcs if n in want])
    for s in STRIP:
        body = body.replace(s, '')
    src = ('#include "ta_func.h"\n#include "ta_utility.h"\n#include "ta_memory.h"\n'
           '#include "ta_func_stream_private.h"\nint TA_MARKER_XYZ;\n' + body + '\n')
    with tempfile.NamedTemporaryFile('w', suffix='.c', delete=False) as f:
        f.write(src)
        tmp = f.name
    inc = ['-I' + os.path.join(TALIB, d) for d in ('include', 'src/ta_common', 'src/ta_func')]
    out = subprocess.run(['gcc', '-E', '-P', '-U__x86_64__', '-U__SSE2_MATH__', '-U__SSE2__',
                          '-U__i386__', '-U__GLIBC__', '-U_M_X64', '-U__x86_64', '-U_M_AMD64', *inc, tmp], capture_output=True, text=True)
    os.unlink(tmp)
    if out.returncode:
        raise RuntimeError(out.stderr)
    pre = out.stdout
    return pre[pre.index('int TA_MARKER_XYZ;') + len('int TA_MARKER_XYZ;'):]


if __name__ == '__main__':
    print(extract(sys.argv[1]))


def all_names():
    """the names of TA-Lib's functions (src/ta_func/ta_<NAME>.c)"""
    import glob
    return sorted(re.match(r'ta_(.*)\.c', os.path.basename(p)).group(1)
                  for p in glob.glob(os.path.join(TALIB, 'src', 'ta_func', 'ta_*.c'))
                  if re.match(r'ta_[A-Z0-9_]+\.c$', os.path.basename(p)))
