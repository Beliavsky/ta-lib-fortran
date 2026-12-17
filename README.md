# ta-lib-fortran

**Technical analysis of market data in modern Fortran.** This is a translation of
[TA-Lib](https://github.com/TA-Lib/ta-lib) 0.8.5 by Mario Fortier (BSD-3-Clause), packaged for the
[Fortran Package Manager](https://fpm.fortran-lang.org). It has all 254 of TA-Lib's functions:

> ta-lib-fortran is an independent translation. It is not affiliated with or endorsed by the
> TA-Lib project. Unlike TA-Lib's other language packages, it is not a wrapper of the C library
> but Fortran throughout.

| Group | Functions | Examples |
| --- | ---: | --- |
| Momentum indicators | 67 | RSI, MACD, stochastics, ADX, CCI, MFI, Williams %R, KST, TSI, Aroon |
| Pattern recognition | 61 | candlestick patterns: engulfing, hammer, doji, morning star, ... |
| Overlap studies | 39 | moving averages (SMA, EMA, WMA, DEMA, TEMA, KAMA, MAMA, T3, HMA, ALMA, ...), Bollinger bands, SAR, supertrend, ichimoku |
| Statistic functions | 17 | standard deviation, linear regression, beta, correlation, percentile |
| Math transforms | 15 | sin, log, sqrt, ... over an array |
| Volatility indicators | 15 | ATR, NATR, true range, Keltner and Donchian channels, ulcer index |
| Volume indicators | 14 | OBV, A/D, Chaikin oscillator, VWAP, ... |
| Math operators | 12 | add, sum, max, min, ... over a window |
| Cycle indicators | 8 | Hilbert transforms (dominant cycle period and phase, sine wave, trend mode) |
| Price transforms | 6 | average, median, typical and weighted close prices |

The results are TA-Lib's, bit for bit, and as fast to compute. All 254 functions on 100,000
bars take 0.50 s, against 0.55 s for TA-Lib's C library built with gcc -O2
(`fpm run --example xbench --profile release` and `tools/ref/bench.c`). It has no dependencies.

```
fpm build
fpm test
fpm run --example xtalib
```

To use it from another fpm project:

```toml
[dependencies]
ta-lib-fortran = { git = "https://github.com/<owner>/ta-lib-fortran" }   # or a path
```

## Two ways to call it

**As Python's talib** (module `talib`): arrays as long as the input, NaN before the first value
(0 for the integer outputs of candle patterns), optional parameters with TA-Lib's defaults.

```fortran
use ta_lib          ! constants such as TA_MAType_EMA
use talib
real(dp), allocatable :: sma20(:), macd(:), signal(:), hist(:)
integer, allocatable :: engulfing(:)

sma20 = sma(close, timeperiod=20)
call macd(close, macd, signal, hist, fastperiod=12, slowperiod=26, signalperiod=9)
engulfing = cdlengulfing(open, high, low, close)      ! 100, 80, -80, -100 or 0
```

Functions of one output are functions. Those of several are subroutines with allocatable outputs
after the inputs. Arguments have talib's names (`real`, `high`, `low`, `close`, `volume`,
`timeperiod`, `matype`, ...). Names that are Fortran intrinsics get the suffix `_ta` (`max_ta`,
`min_ta`, `sum_ta`, `sqrt_ta`, `exp_ta`, `sin_ta`, ...). If TA-Lib reports an error, for example
a parameter out of range, they stop with its error code.

**As TA-Lib's C interface** (module `ta_lib`): the same functions, arguments and return codes.

```fortran
use ta_lib
real(dp) :: out(0:n - 1)
integer :: ret, beg, nb

ret = TA_SMA(0, n - 1, close, 20, beg, nb, out)   ! indices from 0, as in C
! out(0:nb-1) are the values of bars beg, beg+1, ...; ret is TA_SUCCESS or an error code
print *, TA_SMA_Lookback(20)                     ! 19
ret = TA_SMA(0, n - 1, close, TA_INTEGER_DEFAULT, beg, nb, out)   ! the default period
```

Array arguments are indexed from 0 (`x(0:)`), so 1-based arrays can be passed as they are and
index i of TA-Lib is element i+1 of yours. TA-Lib's global settings are there too:

- `TA_SetUnstablePeriod`, with `TA_UNSTABLE_AUTO_PREC_4` and `_8`;
- `TA_SetEMAVariation`;
- `TA_SetCandleSettings` and `TA_RestoreCandleDefaultSettings`.

## How it was made

TA-Lib generates its C functions from templates (`ta_codegen`). The Fortran is translated from
that generated C by `tools/c2f.py`. It takes each function's double-precision version, its
lookback function and helpers, expands TA-Lib's macros with gcc's preprocessor, parses the result
with [pycparser](https://github.com/eliben/pycparser) and writes Fortran from the syntax tree.

- **Exactness:** parentheses follow the C expression tree, so floating-point operations happen in
  the same order, and `fma` is `ieee_fma`. TA-Lib itself is built with `-ffp-contract=off` to be
  exact across its language bindings. Do not compile ta-lib-fortran with options that contract or
  reorder floating point (`-ffast-math`, `-ffp-contract=fast` with `-march=native`), or its
  results may differ in the last bits.
- **C idioms:** `x[i++]` and conditions with side effects become separate statements, and
  `malloc`'d and circular buffers become allocatable arrays.
- **Arguments:** a scalar argument has the `value` attribute, because C changes its copies.

The generated sources are in `src/funcs` (one module per function, 54,000 lines). The constants
(`src/ta_defs.f90`) come from `tools/make_defs.py`. The global settings (`src/ta_common.f90`) were
translated by hand. The talib functions (`src/talib.f90`) come from `tools/make_wrappers.py`.

## Tests

`fpm test` compares ta-lib-fortran with TA-Lib's C library in 3254 calls, and all of them pass. The
comparison is bit for bit, both in the debug build and in the optimized one
(`fpm test --profile release`). Each function runs on 300 bars of synthetic prices with:

- its default parameters, half and double them, a partial range of indices, and TA-Lib's default
  sentinels;
- a parameter out of range and an empty range, which must give the same error codes;
- every moving-average type, for the functions that take one;
- fixed and automatic unstable periods, the first-bar EMA seed, and changed candle settings.

A test of the talib functions checks them against the calls they wrap.

`tools/make_tests.py` writes the data, the C program `tools/ref/make_ref.c` and the Fortran calls
(`test/ta_calls.f90`). It then runs the C program to write `test/reference.txt`: for each call,
the return code, the first index, the number of values, and two 64-bit hashes of the bits of
each output.

## Regenerating

The tools need TA-Lib's source (`TALIB`, by default `c:\c\public_domain\github\ta-lib`), gcc and
Python with pycparser:

```
python tools/c2f.py ALL             # src/funcs/*.f90 and src/ta_lib.f90
python tools/make_defs.py           # src/ta_defs.f90
python tools/make_wrappers.py       # src/talib.f90
python tools/make_tests.py LIBDIR   # tests and reference, with TA-Lib built in LIBDIR
python tools/make_bench.py          # example/xbench.f90 and tools/ref/bench.c
```

TA-Lib's library for the reference is its `src/ta_common/*.c` and `src/ta_func/*.c`, compiled with
`gcc -O2 -ffp-contract=off -Iinclude -Isrc/ta_common -Isrc/ta_func` and archived as
`libta-lib.a`.

## Not translated

- The single-precision input variants (`TA_S_*`).
- The streaming interface (`TA_*_Open`, ...).
- The abstract interface (calling functions by name).
- The language bindings.

## License

MIT for the translation (`LICENSE`). TA-Lib's BSD-3-Clause license (`LICENSE-TA-Lib`) applies
to the code it was translated from.
