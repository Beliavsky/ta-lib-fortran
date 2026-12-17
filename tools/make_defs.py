"""Write src/ta_defs.f90: TA-Lib's enumerations and constants (include/ta_defs.h) as
Fortran parameters, with values printed by a C program compiled against the headers."""
import os
import re
import subprocess
import tempfile

TALIB = os.environ.get('TALIB', r'c:\c\public_domain\github\ta-lib')
HERE = os.path.dirname(os.path.abspath(__file__))
defs = open(os.path.join(TALIB, 'include', 'ta_defs.h')).read()
groups = []
for m in re.finditer(r'typedef enum\s*\{(.*?)\}\s*(\w+);', defs, re.S):
    body = re.sub(r'/\*.*?\*/', '', m.group(1), flags=re.S)
    body = re.sub(r'//[^\n]*', '', body)
    names = [re.match(r'\s*(\w+)', x).group(1) for x in body.split(',') if re.match(r'\s*(\w+)', x)]
    groups.append((m.group(2), names))
extra = ['TA_FUNC_UNST_COUNT', 'TA_INDEX_MAX', 'TA_UNSTABLE_AUTO_PREC_4', 'TA_UNSTABLE_AUTO_PREC_8',
         'TA_INTEGER_DEFAULT']
prog = ['#include <stdio.h>', '#include "ta_libc.h"', 'int main(void){']
for g, names in groups:
    prog.append(f'printf("\\n! {g}\\n");')
    for n in names:
        prog.append(f'printf("integer, parameter :: {n} = %d\\n", (int){n});')
prog.append('printf("\\n! other constants\\n");')
for n in extra:
    prog.append(f'printf("integer, parameter :: {n} = %d\\n", (int)({n}));')
prog.append('printf("integer, parameter :: TA_NB_CANDLE_SETTING = %d\\n", (int)TA_AllCandleSettings);')
prog.append('return 0;}')
with tempfile.TemporaryDirectory() as d:
    c = os.path.join(d, 'defs.c')
    open(c, 'w').write('\n'.join(prog))
    exe = os.path.join(d, 'defs.exe')
    subprocess.run(['gcc', '-I' + os.path.join(TALIB, 'include'), c, '-o', exe], check=True)
    out = subprocess.run([exe], capture_output=True, text=True, check=True).stdout
text = ('!> TA-Lib\'s enumerations and constants (include/ta_defs.h, Copyright (c) 1999-2027\n'
        '!> Mario Fortier, BSD-3-Clause), written by tools/make_defs.py.\n'
        'module ta_defs\nimplicit none\npublic\n' + out.replace('= -2147483648', '= -2147483647 - 1') +
        '\n!> the default of a real optional input\nreal(kind(1.0d0)), parameter :: TA_REAL_DEFAULT = -4.0d37\n'
        'end module ta_defs\n')
open(os.path.join(HERE, '..', 'src', 'ta_defs.f90'), 'w', newline='\n').write(text)
print(text.count('parameter'), 'constants')
