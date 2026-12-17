"""Write the tests of ta-lib-fortran against TA-Lib's C library.

From the interface of each function (meta.py) this writes, for the same scenarios:
  data/test_ohlcv.csv          synthetic prices, volumes, a second series and periods
  tools/ref/make_ref.c         C calls of TA-Lib, printing a hash of each result
  test/ta_calls.f90            the same calls of ta-lib-fortran, comparing the hashes
Then it compiles make_ref.c against TA-Lib (LIBDIR, built with gcc -O2
-ffp-contract=off) and runs it to write test/reference.txt.

Each call is hashed: its return code, outBegIdx, outNBElement and the bits of every
output value (two 64-bit xor-rotate hashes), so the comparison is bit for bit.

Usage: python tools/make_tests.py [LIBDIR]
"""
import os
import random
import subprocess
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from meta import all_meta  # noqa: E402
from extract import TALIB  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.join(HERE, '..')
N = 300
MATYPES = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 12, 13, 14, 15, 16]
INPUT_COLUMN = {'inOpen': 'open', 'inHigh': 'high', 'inLow': 'low', 'inClose': 'close',
                'inVolume': 'volume', 'inReal': 'close', 'inReal0': 'close', 'inReal1': 'real1',
                'inPeriods': 'periods'}
COLUMNS = ['open', 'high', 'low', 'close', 'volume', 'real1', 'periods']


def make_data():
    """a random walk of candles, with dojis, gaps and repeated prices"""
    rng = random.Random(20261217)
    rows = []
    close = 100.0
    real1 = 50.0
    for i in range(N):
        o = round(close * (1 + rng.gauss(0, 0.004)) if rng.random() < 0.3 else close, 2)
        c = round(o * (1 + rng.gauss(0, 0.015)), 2)
        if rng.random() < 0.08:
            c = o                                    # doji
        if rng.random() < 0.05:
            o = round(o * (1 + rng.choice([-1, 1]) * 0.03), 2)   # gap
        h = round(max(o, c) * (1 + abs(rng.gauss(0, 0.006))), 2)
        lo = round(min(o, c) * (1 - abs(rng.gauss(0, 0.006))), 2)
        if rng.random() < 0.1:
            h = max(o, c)                            # no upper shadow
        v = float(rng.randint(1000, 50000))
        if rng.random() < 0.03 and i > 0:
            v = rows[-1][4]                          # unchanged volume
        real1 = round(real1 * (1 + rng.gauss(0, 0.01)) + 0.3 * (c - close), 2)
        p = float(rng.randint(2, 30))
        rows.append((o, h, lo, c, v, real1, p))
        close = c
    with open(os.path.join(ROOT, 'data', 'test_ohlcv.csv'), 'w', newline='\n') as f:
        f.write(','.join(COLUMNS) + '\n')
        for r in rows:
            f.write(','.join(repr(x) for x in r) + '\n')


def clamp(x, lo, hi):
    return max(lo, min(hi, x))


def param_sets(f):
    """(label, values, startIdx, endIdx) of each scenario of a function"""
    opts = f['opts']

    def values(mode):
        vals = []
        for o in opts:
            if o['type'] == 'MA Type':
                d = int(o['default'])
                vals.append({'default': d, 'low': 1, 'high': 2, 'sentinel': 'TA_INTEGER_DEFAULT'}[mode])
                continue
            lo = float(o.get('min', '-3e37'))
            hi = float(o.get('max', '3e37'))
            if o['type'] == 'Integer':
                d = int(float(o['default']))
                v = {'default': d, 'low': d // 2 if d > 1 else d,
                     'high': d * 2 if d > 0 else 3, 'sentinel': None}[mode]
                vals.append('TA_INTEGER_DEFAULT' if mode == 'sentinel' else
                            int(clamp(v, lo, hi)))
            else:
                d = float(o['default'])
                v = {'default': d, 'low': d * 0.5, 'high': d * 1.5, 'sentinel': None}[mode]
                vals.append('TA_REAL_DEFAULT' if mode == 'sentinel' else clamp(v, lo, hi))
        return vals

    sets = [('d', values('default'), 0, N - 1), ('l', values('low'), 0, N - 1),
            ('h', values('high'), 0, N - 1), ('r', values('default'), 150, 280),
            ('s', values('sentinel'), 0, N - 1)]
    # errors: a parameter above its range, and an empty index range
    for k, o in enumerate(opts):
        if o['type'] == 'Integer' and 'max' in o and float(o['max']) < 2e9:
            v = values('default')
            v[k] = int(float(o['max'])) + 1
            sets.append((f'x{k}', v, 0, N - 1))
            break
    sets.append(('e', values('default'), 10, 5))
    for k, o in enumerate(opts):
        if o['type'] == 'MA Type':
            for t in MATYPES:
                v = values('default')
                v[k] = t
                sets.append((f'm{k}_{t}', v, 0, N - 1))
    return sets


# global settings: (label, C statements, Fortran statements)
GLOBALS = [
    ('u7', ['TA_SetUnstablePeriod(TA_FUNC_UNST_ALL, 7);'],
     ['ret = TA_SetUnstablePeriod(TA_FUNC_UNST_ALL, 7)']),
    ('ua4', ['TA_SetUnstablePeriod(TA_FUNC_UNST_ALL, TA_UNSTABLE_AUTO_PREC_4);'],
     ['ret = TA_SetUnstablePeriod(TA_FUNC_UNST_ALL, TA_UNSTABLE_AUTO_PREC_4)']),
    ('ua8', ['TA_SetUnstablePeriod(TA_FUNC_UNST_ALL, TA_UNSTABLE_AUTO_PREC_8);'],
     ['ret = TA_SetUnstablePeriod(TA_FUNC_UNST_ALL, TA_UNSTABLE_AUTO_PREC_8)']),
    ('ev', ['TA_SetEMAVariation(TA_EMAVariation_FIRST_BAR_SEED);'],
     ['ret = TA_SetEMAVariation(TA_EMAVariation_FIRST_BAR_SEED)']),
    ('cs', ['TA_SetCandleSettings(TA_BodyLong, TA_RangeType_HighLow, 5, 0.8);',
            'TA_SetCandleSettings(TA_ShadowLong, TA_RangeType_Shadows, 3, 0.5);',
            'TA_SetCandleSettings(TA_Near, TA_RangeType_RealBody, 8, 0.4);'],
     ['ret = TA_SetCandleSettings(TA_BodyLong, TA_RangeType_HighLow, 5, 0.8_dp)',
      'ret = TA_SetCandleSettings(TA_ShadowLong, TA_RangeType_Shadows, 3, 0.5_dp)',
      'ret = TA_SetCandleSettings(TA_Near, TA_RangeType_RealBody, 8, 0.4_dp)']),
]
RESET_C = ['TA_SetUnstablePeriod(TA_FUNC_UNST_ALL, 0);', 'TA_SetEMAVariation(TA_EMAVariation_SMA_SEED);',
           'TA_RestoreCandleDefaultSettings(TA_AllCandleSettings);']
RESET_F = ['ret = TA_SetUnstablePeriod(TA_FUNC_UNST_ALL, 0)',
           'ret = TA_SetEMAVariation(TA_EMAVariation_SMA_SEED)',
           'ret = TA_RestoreCandleDefaultSettings(TA_AllCandleSettings)']


def c_value(v):
    return v if isinstance(v, str) else repr(v)


def f_value(v, kind):
    if isinstance(v, str):
        return v
    if kind == 'dbl':
        return repr(float(v)) + '_dp'
    return str(v)


def c_call(f, label, vals, s, e):
    ins = [INPUT_COLUMN[n] for n, _ in f['inputs']]
    outs = []
    lines = ['{']
    for k, (n, kind) in enumerate(f['outputs']):
        t = 'double' if kind == 'dbl' else 'int'
        lines.append(f'  static {t} o{k}[{N}];')
        outs.append(f'o{k}')
    args = [str(s), str(e)] + ins + [c_value(v) for v in vals] + ['&beg', '&nb'] + outs
    lines.append(f'  ret = TA_{f["name"]}({", ".join(args)});')
    lines.append(f'  printf("%s %d %d %d", "{f["name"]}.{label}", (int)ret, beg, nb);')
    for k, (n, kind) in enumerate(f['outputs']):
        lines.append(f'  hash_{kind}(o{k}, ret == TA_SUCCESS ? nb : 0);')
    lines.append('  printf("\\n");')
    lines.append('}')
    return lines


def f_call(f, label, vals, s, e):
    ins = [INPUT_COLUMN[n] for n, _ in f['inputs']]
    outs = [f'od{k}' if kind == 'dbl' else f'oi{k}' for k, (_, kind) in enumerate(f['outputs'])]
    args = [str(s), str(e)] + ins + [f_value(v, o['kind']) for v, o in zip(vals, f['opts'])] + \
        ['beg', 'nb'] + outs
    lines = [f'ret = TA_{f["name"]}({", ".join(args)})',
             f'call start_result(\'{f["name"]}.{label}\', ret, beg, nb)']
    for k, (_, kind) in enumerate(f['outputs']):
        lines.append(f'call add_output({"od" if kind == "dbl" else "oi"}{k}, merge(nb, 0, ret == TA_SUCCESS))')
    lines.append('call end_result()')
    return lines


def wrap_f(line, width=120):
    out = []
    while len(line) > width:
        cut = line.rfind(', ', 0, width) + 2
        out.append(line[:cut].rstrip() + ' &')
        line = '   ' + line[cut:]
    out.append(line)
    return out


def main():
    libdir = sys.argv[1] if len(sys.argv) > 1 else os.environ.get('TALIB_LIBDIR')
    make_data()
    metas = all_meta()
    # C
    c = ['/* written by tools/make_tests.py: TA-Lib results for test/reference.txt */',
         '#include <stdio.h>', '#include <stdlib.h>', '#include <string.h>', '#include <stdint.h>',
         '#include "ta_libc.h"',
         f'static double open[{N}], high[{N}], low[{N}], close[{N}], volume[{N}], real1[{N}], periods[{N}];',
         'static uint64_t rotl(uint64_t x, int r) { r &= 63; return r ? (x << r) | (x >> (64 - r)) : x; }',
         'static void hash_bits(const uint64_t *b, int n) {',
         '  uint64_t h1 = 0, h2 = 0; int i;',
         '  for (i = 0; i < n; i++) { h1 = rotl(h1, 7) ^ b[i]; h2 ^= rotl(b[i], i % 63 + 1); }',
         '  printf(" %lld %lld", (long long)h1, (long long)h2); }',
         'static void hash_dbl(const double *x, int n) {',
         '  uint64_t *b = malloc(sizeof(uint64_t) * (n > 0 ? n : 1)); int i;',
         '  for (i = 0; i < n; i++) { if (x[i] != x[i]) b[i] = 0x7ff8000000000000ULL; else memcpy(&b[i], &x[i], 8); }',
         '  hash_bits(b, n); free(b); }',
         'static void hash_int(const int *x, int n) {',
         '  uint64_t *b = malloc(sizeof(uint64_t) * (n > 0 ? n : 1)); int i;',
         '  for (i = 0; i < n; i++) b[i] = (uint64_t)(int64_t)x[i];',
         '  hash_bits(b, n); free(b); }',
         'int main(void) {',
         '  int beg, nb, i; TA_RetCode ret; char line[512];',
         '  FILE *fp = fopen("data/test_ohlcv.csv", "r");',
         '  if (!fp) return 1;',
         '  fgets(line, sizeof line, fp);',
         f'  for (i = 0; i < {N}; i++) {{',
         '    if (fscanf(fp, "%lf,%lf,%lf,%lf,%lf,%lf,%lf", &open[i], &high[i], &low[i], &close[i],'
         ' &volume[i], &real1[i], &periods[i]) != 7) return 2; }',
         '  fclose(fp);',
         '  TA_Initialize();']
    # Fortran: one subroutine per function (smaller units to compile)
    fsubs = []
    fcalls = []
    for f in metas:
        sets = param_sets(f)
        body_c = []
        body_f = []
        for label, vals, s, e in sets:
            body_c += c_call(f, label, vals, s, e)
            body_f += f_call(f, label, vals, s, e)
        for g, cset, fset in GLOBALS:
            label, vals, s, e = sets[0]
            body_c += [x for x in cset]
            body_f += fset
            body_c += c_call(f, g, vals, s, e)
            body_f += f_call(f, g, vals, s, e)
            body_c += RESET_C
            body_f += RESET_F
        c += ['  ' + x for x in body_c]
        sub = f'test_{f["name"].lower()}'
        fcalls.append(f'call {sub}()')
        fsubs.append(f'subroutine {sub}()')
        nd = sum(1 for _, k in f['outputs'] if k == 'dbl')
        ni = len(f['outputs']) - nd
        decl = []
        for k, (_, kind) in enumerate(f['outputs']):
            decl.append(f'   real(dp) :: od{k}(0:{N - 1})' if kind == 'dbl' else
                        f'   integer :: oi{k}(0:{N - 1})')
        fsubs += decl + ['   integer :: ret, beg, nb']
        for x in body_f:
            fsubs += ['   ' + y for y in wrap_f(x)]
        fsubs.append(f'end subroutine {sub}')
        fsubs.append('')
        del nd, ni
    c += ['  TA_Shutdown();', '  return 0;', '}']
    os.makedirs(os.path.join(HERE, 'ref'), exist_ok=True)
    open(os.path.join(HERE, 'ref', 'make_ref.c'), 'w', newline='\n').write('\n'.join(c) + '\n')
    ftext = ['!> The calls of the tests (written by tools/make_tests.py): each function of',
             '!> ta-lib-fortran in the scenarios of tools/ref/make_ref.c, which writes TA-Lib\'s results.',
             'module ta_calls', 'use ta_lib', 'use ta_test_utils', 'implicit none', 'private',
             'public :: run_all_calls', '', 'contains', '', 'subroutine run_all_calls()']
    ftext += ['   ' + x for x in fcalls]
    ftext += ['end subroutine run_all_calls', ''] + fsubs + ['end module ta_calls', '']
    open(os.path.join(ROOT, 'test', 'ta_calls.f90'), 'w', newline='\n').write('\n'.join(ftext))
    print(sum(len(param_sets(f)) + len(GLOBALS) for f in metas), 'calls')
    if libdir:
        exe = os.path.join(libdir, 'make_ref.exe')
        subprocess.run(['gcc', '-O2', '-ffp-contract=off', '-I' + os.path.join(TALIB, 'include'),
                        os.path.join(HERE, 'ref', 'make_ref.c'), '-L' + libdir, '-lta-lib', '-lm',
                        '-o', exe], check=True)
        out = subprocess.run([exe], capture_output=True, text=True, cwd=ROOT, check=True).stdout
        open(os.path.join(ROOT, 'test', 'reference.txt'), 'w', newline='\n').write(out)
        print(out.count('\n'), 'reference lines')


if __name__ == '__main__':
    main()
