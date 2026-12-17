"""Write example/xbench.f90 and tools/ref/bench.c: every function with its default
parameters on the same 100000 bars, timed, in ta-lib-fortran and in TA-Lib's C library."""
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from meta import all_meta  # noqa: E402
from make_tests import INPUT_COLUMN  # noqa: E402

HERE = os.path.dirname(os.path.abspath(__file__))
N = 100000
REPS = 3
DATA_C = '''  { unsigned long long s = 12345; double p = 100.0;
    for (i = 0; i < N; i++) {
      double u1, u2, u3, u4;
      s = s * 6364136223846793005ULL + 1442695040888963407ULL; u1 = (double)(s >> 11) / 9007199254740992.0;
      s = s * 6364136223846793005ULL + 1442695040888963407ULL; u2 = (double)(s >> 11) / 9007199254740992.0;
      s = s * 6364136223846793005ULL + 1442695040888963407ULL; u3 = (double)(s >> 11) / 9007199254740992.0;
      s = s * 6364136223846793005ULL + 1442695040888963407ULL; u4 = (double)(s >> 11) / 9007199254740992.0;
      open[i] = p; close[i] = p * (1.0 + 0.02 * (u1 - 0.5));
      high[i] = (open[i] > close[i] ? open[i] : close[i]) * (1.0 + 0.01 * u2);
      low[i] = (open[i] < close[i] ? open[i] : close[i]) * (1.0 - 0.01 * u3);
      volume[i] = 1000.0 + 50000.0 * u4; real1[i] = 0.5 * close[i] + 10.0 * u2; periods[i] = 2.0 + (int)(28.0 * u4);
      p = close[i]; } }'''


def main():
    metas = all_meta()
    c = ['/* written by tools/make_bench.py */', '#include <stdio.h>', '#include <time.h>',
         '#include "ta_libc.h"', f'#define N {N}',
         'static double open[N], high[N], low[N], close[N], volume[N], real1[N], periods[N];',
         'static double od[4][N]; static int oi[4][N];',
         'int main(void) {', '  int i, r, beg, nb; double total = 0.0;', DATA_C, '  TA_Initialize();']
    f = ['!> Time every function with its default parameters on 100000 bars (written by',
         '!> tools/make_bench.py; tools/ref/bench.c times TA-Lib\'s C library the same way)',
         'program xbench', 'use ta_lib', 'implicit none', f'integer, parameter :: n = {N}',
         'real(dp), allocatable :: open(:), high(:), low(:), close(:), volume(:), real1(:), periods(:)',
         'real(dp), allocatable :: od(:, :)', 'integer, allocatable :: oi(:, :)',
         'integer :: i, r, beg, nb, ret', 'integer(int64) :: s, t0, t1, rate', 'real(dp) :: p, u(4)',
         'allocate (open(0:n - 1), high(0:n - 1), low(0:n - 1), close(0:n - 1), volume(0:n - 1), &',
         '   real1(0:n - 1), periods(0:n - 1), od(0:n - 1, 0:3), oi(0:n - 1, 0:3))',
         's = 12345', 'p = 100', 'do i = 0, n - 1', '   do r = 1, 4',
         '      s = s*6364136223846793005_int64 + 1442695040888963407_int64',
         '      u(r) = real(shiftr(s, 11), dp)/9007199254740992.0_dp', '   end do',
         '   open(i) = p', '   close(i) = p*(1 + 0.02_dp*(u(1) - 0.5_dp))',
         '   high(i) = max(open(i), close(i))*(1 + 0.01_dp*u(2))',
         '   low(i) = min(open(i), close(i))*(1 - 0.01_dp*u(3))',
         '   volume(i) = 1000 + 50000*u(4)', '   real1(i) = 0.5_dp*close(i) + 10*u(2)',
         '   periods(i) = 2 + int(28*u(4))', '   p = close(i)', 'end do',
         'call system_clock(t0, rate)', f'do r = 1, {REPS}']
    c.append('  { clock_t t0 = clock();')
    c.append(f'  for (r = 0; r < {REPS}; r++) {{')
    for m in metas:
        ins = [INPUT_COLUMN[n] for n, _ in m['inputs']]
        nd = ni = 0
        couts, fouts = [], []
        for _, kind in m['outputs']:
            if kind == 'dbl':
                couts.append(f'od[{nd}]')
                fouts.append(f'od(:, {nd})')
                nd += 1
            else:
                couts.append(f'oi[{ni}]')
                fouts.append(f'oi(:, {ni})')
                ni += 1
        copts = ['TA_REAL_DEFAULT' if o['kind'] == 'dbl' else 'TA_INTEGER_DEFAULT' for o in m['opts']]
        c.append(f'    TA_{m["name"]}(0, N - 1, {", ".join(ins + copts)}, &beg, &nb, {", ".join(couts)});')
        line = f'   ret = TA_{m["name"]}(0, n - 1, {", ".join(ins + copts + ["beg", "nb"] + fouts)})'
        while len(line) > 120:
            cut = line.rfind(', ', 0, 115) + 2
            f.append(line[:cut].rstrip() + ' &')
            line = '      ' + line[cut:]
        f.append(line)
    c += ['  }', '  printf("TA-Lib (C): %.3f s for all functions on %d bars\\n",',
          f'         (double)(clock() - t0) / CLOCKS_PER_SEC / {REPS}, N); }}',
          '  for (i = 0; i < N; i++) total += od[0][i];', '  return total == 12345.678;', '}']
    f += ['end do', 'call system_clock(t1)',
          f'write (*, \'(a,f0.3,a,i0,a)\') \'ta-lib-fortran: \', real(t1 - t0, dp)/rate/{REPS}, \' s for all functions on \', n, \' bars\'',
          'end program xbench']
    open(os.path.join(HERE, 'ref', 'bench.c'), 'w', newline='\n').write('\n'.join(c) + '\n')
    open(os.path.join(HERE, '..', 'example', 'xbench.f90'), 'w', newline='\n').write('\n'.join(f) + '\n')


if __name__ == '__main__':
    main()
