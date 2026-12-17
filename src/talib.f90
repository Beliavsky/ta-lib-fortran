!> Functions of ta-lib-fortran in the style of Python's talib (written by
!> tools/make_wrappers.py): arrays as long as their inputs (from 1), NaN (or 0 for
!> integer outputs) before the first value, optional parameters with TA-Lib's
!> defaults, and an error stop if TA-Lib reports an error. Functions of several
!> outputs are subroutines with the outputs after the inputs. Names that are
!> Fortran intrinsics get the suffix _ta (max_ta, sqrt_ta, ...).
module talib
use ta_lib
use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
implicit none
private
public :: ac, accbands, acos_ta, ad, add, adosc, adr, adx, adxr, alligator, alma, ao, apo, aroon, &
   aroonosc, asi, asin_ta, atan_ta, atr, avgdev, avgprice, bbands, bbw, beta, bop, cci, cdl2crows, &
   cdl3blackcrows, cdl3inside, cdl3linestrike, cdl3outside, cdl3starsinsouth, cdl3whitesoldiers, &
   cdlabandonedbaby, cdladvanceblock, cdlbelthold, cdlbreakaway, cdlclosingmarubozu, &
   cdlconcealbabyswall, cdlcounterattack, cdldarkcloudcover, cdldoji, cdldojistar, &
   cdldragonflydoji, cdlengulfing, cdleveningdojistar, cdleveningstar, cdlgapsidesidewhite, &
   cdlgravestonedoji, cdlhammer, cdlhangingman, cdlharami, cdlharamicross, cdlhighwave, cdlhikkake, &
   cdlhikkakemod, cdlhomingpigeon, cdlidentical3crows, cdlinneck, cdlinvertedhammer, cdlkicking, &
   cdlkickingbylength, cdlladderbottom, cdllongleggeddoji, cdllongline, cdlmarubozu, &
   cdlmatchinglow, cdlmathold, cdlmorningdojistar, cdlmorningstar, cdlonneck, cdlpiercing, &
   cdlrickshawman, cdlrisefall3methods, cdlseparatinglines, cdlshootingstar, cdlshortline, &
   cdlspinningtop, cdlstalledpattern, cdlsticksandwich, cdltakuri, cdltasukigap, cdlthrusting, &
   cdltristar, cdlunique3river, cdlupsidegap2crows, cdlxsidegap3methods, ce, ceil, cg, chop, &
   choptr, cksp, cmf, cmo, cmou, coppock, correl, cos_ta, cosh_ta, cpr, crsi, cti, cumsum, cvi, &
   dema, disparity, div, donchian, dosc, dpo, dx, efi, ema, emv, er, eri, exp_ta, fisher, floor_ta, &
   fosc, fractal, frama, gator, ha, hma, ht_dcperiod, ht_dcphase, ht_phasor, ht_sine, ht_trendline, &
   ht_trendmode, hv, ibs, ichimoku, imi, kama, kc, kdj, kst, kstext, kurtosis, kvo, linearreg, &
   linearreg_angle, linearreg_intercept, linearreg_slope, ln, log10_ta, ma, macd, macdext, macdfix, &
   macdv, maenv, mama, marketfi, massi, mavp, max_ta, maxdd, maxindex, mcgd, median, medprice, mfi, &
   midpoint, midprice, min_ta, minindex, minmax, minmaxindex, minus_di, minus_dm, mom, mult, natr, &
   nvi, obv, percentb, percentile, percentrank, plus_di, plus_dm, ppo, pso, psy, pvi, pvo, pvt, &
   qstick, rma, roc, rocp, rocr, rocr100, rogerssatchell, rsi, rvi, rvir, rvol, sar, sarext, &
   sharpe, si, sin_ta, sinh_ta, skew, sma, smi, sortino, sqrt_ta, sqzmom, ssf, stc, stddev, stoch, &
   stochf, stochrsi, sub, sum_ta, supertrend, swak_2php, swak_bp, swak_butter, swak_gauss, swak_hp, &
   t3, tan_ta, tanh_ta, tema, trange, trima, trix, tsf, tsi, typprice, ulcer, ulcer_roll, ultosc, &
   var, vhf, vidya, vortex, vwap, vwma, wad, wavetrend, wclprice, willr, wma, zigzag, zlema, zscore

contains

!> a quiet NaN
pure real(dp) function nan_value()
   nan_value = ieee_value(0.0_dp, ieee_quiet_nan)
end function nan_value

!> stop with TA-Lib's error code
subroutine ta_fail(name, ret)
   character(len=*), intent(in) :: name
   integer, intent(in) :: ret
   character(len=16) :: code
   write (code, '(i0)') ret
   error stop name//': TA-Lib error '//trim(code)//' (2: bad parameter)'
end subroutine ta_fail

!> Accelerator/Decelerator Oscillator (Momentum Indicators): TA_AC
function ac(high, low, fastperiod, slowperiod, signalperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: fastperiod
   integer, intent(in), optional :: slowperiod
   integer, intent(in), optional :: signalperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_fastperiod
   integer :: p_slowperiod
   integer :: p_signalperiod
   n = size(high)
   if (size(low) /= n) error stop 'ac: inputs of different lengths'
   p_fastperiod = TA_INTEGER_DEFAULT
   if (present(fastperiod)) p_fastperiod = fastperiod
   p_slowperiod = TA_INTEGER_DEFAULT
   if (present(slowperiod)) p_slowperiod = slowperiod
   p_signalperiod = TA_INTEGER_DEFAULT
   if (present(signalperiod)) p_signalperiod = signalperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_AC(0, n - 1, high, low, p_fastperiod, p_slowperiod, p_signalperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ac', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ac

!> Acceleration Bands (Overlap Studies): TA_ACCBANDS
subroutine accbands(high, low, close, realupperband, realmiddleband, reallowerband, timeperiod)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: realupperband(:)
   real(dp), allocatable, intent(out) :: realmiddleband(:)
   real(dp), allocatable, intent(out) :: reallowerband(:)
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'accbands: inputs of different lengths'
   if (size(close) /= n) error stop 'accbands: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (realupperband(n))
   realupperband = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (realmiddleband(n))
   realmiddleband = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (reallowerband(n))
   reallowerband = nan_value()
   if (n == 0) return
   ret = TA_ACCBANDS(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0, t1, t2)
   if (ret /= TA_SUCCESS) call ta_fail('accbands', ret)
   if (nb > 0) realupperband(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) realmiddleband(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) reallowerband(beg + 1:beg + nb) = t2(0:nb - 1)
end subroutine accbands

!> Vector Trigonometric ACos (Math Transform): TA_ACOS
function acos_ta(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ACOS(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('acos_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function acos_ta

!> Chaikin A/D Line (Volume Indicators): TA_AD
function ad(high, low, close, volume) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(high))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(high)
   if (size(low) /= n) error stop 'ad: inputs of different lengths'
   if (size(close) /= n) error stop 'ad: inputs of different lengths'
   if (size(volume) /= n) error stop 'ad: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_AD(0, n - 1, high, low, close, volume, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ad', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ad

!> Vector Arithmetic Add (Math Operators): TA_ADD
function add(real0, real1) result(out)
   real(dp), intent(in) :: real0(:)
   real(dp), intent(in) :: real1(:)
   real(dp) :: out(size(real0))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real0)
   if (size(real1) /= n) error stop 'add: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ADD(0, n - 1, real0, real1, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('add', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function add

!> Chaikin A/D Oscillator (Volume Indicators): TA_ADOSC
function adosc(high, low, close, volume, fastperiod, slowperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: fastperiod
   integer, intent(in), optional :: slowperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_fastperiod
   integer :: p_slowperiod
   n = size(high)
   if (size(low) /= n) error stop 'adosc: inputs of different lengths'
   if (size(close) /= n) error stop 'adosc: inputs of different lengths'
   if (size(volume) /= n) error stop 'adosc: inputs of different lengths'
   p_fastperiod = TA_INTEGER_DEFAULT
   if (present(fastperiod)) p_fastperiod = fastperiod
   p_slowperiod = TA_INTEGER_DEFAULT
   if (present(slowperiod)) p_slowperiod = slowperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ADOSC(0, n - 1, high, low, close, volume, p_fastperiod, p_slowperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('adosc', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function adosc

!> Average Day Range (Volatility Indicators): TA_ADR
function adr(high, low, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'adr: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ADR(0, n - 1, high, low, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('adr', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function adr

!> Average Directional Movement Index (Momentum Indicators): TA_ADX
function adx(high, low, close, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'adx: inputs of different lengths'
   if (size(close) /= n) error stop 'adx: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ADX(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('adx', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function adx

!> Average Directional Movement Index Rating (Momentum Indicators): TA_ADXR
function adxr(high, low, close, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'adxr: inputs of different lengths'
   if (size(close) /= n) error stop 'adxr: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ADXR(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('adxr', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function adxr

!> Williams Alligator (Overlap Studies): TA_ALLIGATOR
subroutine alligator(high, low, jaw, teeth, lips, jawperiod, jawshift, teethperiod, teethshift, lipsperiod, &
   lipsshift)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), allocatable, intent(out) :: jaw(:)
   real(dp), allocatable, intent(out) :: teeth(:)
   real(dp), allocatable, intent(out) :: lips(:)
   integer, intent(in), optional :: jawperiod
   integer, intent(in), optional :: jawshift
   integer, intent(in), optional :: teethperiod
   integer, intent(in), optional :: teethshift
   integer, intent(in), optional :: lipsperiod
   integer, intent(in), optional :: lipsshift
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   integer :: n, beg, nb, ret
   integer :: p_jawperiod
   integer :: p_jawshift
   integer :: p_teethperiod
   integer :: p_teethshift
   integer :: p_lipsperiod
   integer :: p_lipsshift
   n = size(high)
   if (size(low) /= n) error stop 'alligator: inputs of different lengths'
   p_jawperiod = TA_INTEGER_DEFAULT
   if (present(jawperiod)) p_jawperiod = jawperiod
   p_jawshift = TA_INTEGER_DEFAULT
   if (present(jawshift)) p_jawshift = jawshift
   p_teethperiod = TA_INTEGER_DEFAULT
   if (present(teethperiod)) p_teethperiod = teethperiod
   p_teethshift = TA_INTEGER_DEFAULT
   if (present(teethshift)) p_teethshift = teethshift
   p_lipsperiod = TA_INTEGER_DEFAULT
   if (present(lipsperiod)) p_lipsperiod = lipsperiod
   p_lipsshift = TA_INTEGER_DEFAULT
   if (present(lipsshift)) p_lipsshift = lipsshift
   allocate (t0(0:max(n, 1) - 1))
   allocate (jaw(n))
   jaw = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (teeth(n))
   teeth = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (lips(n))
   lips = nan_value()
   if (n == 0) return
   ret = TA_ALLIGATOR(0, n - 1, high, low, p_jawperiod, p_jawshift, p_teethperiod, p_teethshift, &
   p_lipsperiod, p_lipsshift, beg, nb, t0, t1, t2)
   if (ret /= TA_SUCCESS) call ta_fail('alligator', ret)
   if (nb > 0) jaw(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) teeth(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) lips(beg + 1:beg + nb) = t2(0:nb - 1)
end subroutine alligator

!> Arnaud Legoux Moving Average (Overlap Studies): TA_ALMA
function alma(real, timeperiod, sigma, offset) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: sigma
   real(dp), intent(in), optional :: offset
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_sigma
   real(dp) :: p_offset
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_sigma = TA_REAL_DEFAULT
   if (present(sigma)) p_sigma = sigma
   p_offset = TA_REAL_DEFAULT
   if (present(offset)) p_offset = offset
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ALMA(0, n - 1, real, p_timeperiod, p_sigma, p_offset, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('alma', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function alma

!> Awesome Oscillator (Momentum Indicators): TA_AO
function ao(high, low, fastperiod, slowperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: fastperiod
   integer, intent(in), optional :: slowperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_fastperiod
   integer :: p_slowperiod
   n = size(high)
   if (size(low) /= n) error stop 'ao: inputs of different lengths'
   p_fastperiod = TA_INTEGER_DEFAULT
   if (present(fastperiod)) p_fastperiod = fastperiod
   p_slowperiod = TA_INTEGER_DEFAULT
   if (present(slowperiod)) p_slowperiod = slowperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_AO(0, n - 1, high, low, p_fastperiod, p_slowperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ao', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ao

!> Absolute Price Oscillator (Momentum Indicators): TA_APO
function apo(real, fastperiod, slowperiod, matype) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: fastperiod
   integer, intent(in), optional :: slowperiod
   integer, intent(in), optional :: matype
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_fastperiod
   integer :: p_slowperiod
   integer :: p_matype
   n = size(real)
   p_fastperiod = TA_INTEGER_DEFAULT
   if (present(fastperiod)) p_fastperiod = fastperiod
   p_slowperiod = TA_INTEGER_DEFAULT
   if (present(slowperiod)) p_slowperiod = slowperiod
   p_matype = TA_INTEGER_DEFAULT
   if (present(matype)) p_matype = matype
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_APO(0, n - 1, real, p_fastperiod, p_slowperiod, p_matype, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('apo', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function apo

!> Aroon (Momentum Indicators): TA_AROON
subroutine aroon(high, low, aroondown, aroonup, timeperiod)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), allocatable, intent(out) :: aroondown(:)
   real(dp), allocatable, intent(out) :: aroonup(:)
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'aroon: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (aroondown(n))
   aroondown = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (aroonup(n))
   aroonup = nan_value()
   if (n == 0) return
   ret = TA_AROON(0, n - 1, high, low, p_timeperiod, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('aroon', ret)
   if (nb > 0) aroondown(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) aroonup(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine aroon

!> Aroon Oscillator (Momentum Indicators): TA_AROONOSC
function aroonosc(high, low, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'aroonosc: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_AROONOSC(0, n - 1, high, low, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('aroonosc', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function aroonosc

!> Wilder Accumulative Swing Index (Momentum Indicators): TA_ASI
function asi(open, high, low, close, limitmove) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(open))
   real(dp), intent(in), optional :: limitmove
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   real(dp) :: p_limitmove
   n = size(open)
   if (size(high) /= n) error stop 'asi: inputs of different lengths'
   if (size(low) /= n) error stop 'asi: inputs of different lengths'
   if (size(close) /= n) error stop 'asi: inputs of different lengths'
   p_limitmove = TA_REAL_DEFAULT
   if (present(limitmove)) p_limitmove = limitmove
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ASI(0, n - 1, open, high, low, close, p_limitmove, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('asi', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function asi

!> Vector Trigonometric ASin (Math Transform): TA_ASIN
function asin_ta(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ASIN(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('asin_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function asin_ta

!> Vector Trigonometric ATan (Math Transform): TA_ATAN
function atan_ta(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ATAN(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('atan_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function atan_ta

!> Average True Range (Volatility Indicators): TA_ATR
function atr(high, low, close, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'atr: inputs of different lengths'
   if (size(close) /= n) error stop 'atr: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ATR(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('atr', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function atr

!> Average Deviation (Price Transform): TA_AVGDEV
function avgdev(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_AVGDEV(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('avgdev', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function avgdev

!> Average Price (Price Transform): TA_AVGPRICE
function avgprice(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(open))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'avgprice: inputs of different lengths'
   if (size(low) /= n) error stop 'avgprice: inputs of different lengths'
   if (size(close) /= n) error stop 'avgprice: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_AVGPRICE(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('avgprice', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function avgprice

!> Bollinger Bands (Overlap Studies): TA_BBANDS
subroutine bbands(real, realupperband, realmiddleband, reallowerband, timeperiod, nbdevup, nbdevdn, matype)
   real(dp), intent(in) :: real(:)
   real(dp), allocatable, intent(out) :: realupperband(:)
   real(dp), allocatable, intent(out) :: realmiddleband(:)
   real(dp), allocatable, intent(out) :: reallowerband(:)
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: nbdevup
   real(dp), intent(in), optional :: nbdevdn
   integer, intent(in), optional :: matype
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_nbdevup
   real(dp) :: p_nbdevdn
   integer :: p_matype
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_nbdevup = TA_REAL_DEFAULT
   if (present(nbdevup)) p_nbdevup = nbdevup
   p_nbdevdn = TA_REAL_DEFAULT
   if (present(nbdevdn)) p_nbdevdn = nbdevdn
   p_matype = TA_INTEGER_DEFAULT
   if (present(matype)) p_matype = matype
   allocate (t0(0:max(n, 1) - 1))
   allocate (realupperband(n))
   realupperband = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (realmiddleband(n))
   realmiddleband = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (reallowerband(n))
   reallowerband = nan_value()
   if (n == 0) return
   ret = TA_BBANDS(0, n - 1, real, p_timeperiod, p_nbdevup, p_nbdevdn, p_matype, beg, nb, t0, t1, t2)
   if (ret /= TA_SUCCESS) call ta_fail('bbands', ret)
   if (nb > 0) realupperband(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) realmiddleband(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) reallowerband(beg + 1:beg + nb) = t2(0:nb - 1)
end subroutine bbands

!> Bollinger BandWidth (Volatility Indicators): TA_BBW
function bbw(real, timeperiod, nbdevup, nbdevdn, matype) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: nbdevup
   real(dp), intent(in), optional :: nbdevdn
   integer, intent(in), optional :: matype
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_nbdevup
   real(dp) :: p_nbdevdn
   integer :: p_matype
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_nbdevup = TA_REAL_DEFAULT
   if (present(nbdevup)) p_nbdevup = nbdevup
   p_nbdevdn = TA_REAL_DEFAULT
   if (present(nbdevdn)) p_nbdevdn = nbdevdn
   p_matype = TA_INTEGER_DEFAULT
   if (present(matype)) p_matype = matype
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_BBW(0, n - 1, real, p_timeperiod, p_nbdevup, p_nbdevdn, p_matype, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('bbw', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function bbw

!> Beta (Statistic Functions): TA_BETA
function beta(real0, real1, timeperiod) result(out)
   real(dp), intent(in) :: real0(:)
   real(dp), intent(in) :: real1(:)
   real(dp) :: out(size(real0))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real0)
   if (size(real1) /= n) error stop 'beta: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_BETA(0, n - 1, real0, real1, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('beta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function beta

!> Balance Of Power (Momentum Indicators): TA_BOP
function bop(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(open))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'bop: inputs of different lengths'
   if (size(low) /= n) error stop 'bop: inputs of different lengths'
   if (size(close) /= n) error stop 'bop: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_BOP(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('bop', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function bop

!> Commodity Channel Index (Momentum Indicators): TA_CCI
function cci(high, low, close, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'cci: inputs of different lengths'
   if (size(close) /= n) error stop 'cci: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_CCI(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cci', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cci

!> Two Crows (Pattern Recognition): TA_CDL2CROWS
function cdl2crows(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdl2crows: inputs of different lengths'
   if (size(low) /= n) error stop 'cdl2crows: inputs of different lengths'
   if (size(close) /= n) error stop 'cdl2crows: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDL2CROWS(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdl2crows', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdl2crows

!> Three Black Crows (Pattern Recognition): TA_CDL3BLACKCROWS
function cdl3blackcrows(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdl3blackcrows: inputs of different lengths'
   if (size(low) /= n) error stop 'cdl3blackcrows: inputs of different lengths'
   if (size(close) /= n) error stop 'cdl3blackcrows: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDL3BLACKCROWS(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdl3blackcrows', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdl3blackcrows

!> Three Inside Up/Down (Pattern Recognition): TA_CDL3INSIDE
function cdl3inside(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdl3inside: inputs of different lengths'
   if (size(low) /= n) error stop 'cdl3inside: inputs of different lengths'
   if (size(close) /= n) error stop 'cdl3inside: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDL3INSIDE(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdl3inside', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdl3inside

!> Three-Line Strike (Pattern Recognition): TA_CDL3LINESTRIKE
function cdl3linestrike(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdl3linestrike: inputs of different lengths'
   if (size(low) /= n) error stop 'cdl3linestrike: inputs of different lengths'
   if (size(close) /= n) error stop 'cdl3linestrike: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDL3LINESTRIKE(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdl3linestrike', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdl3linestrike

!> Three Outside Up/Down (Pattern Recognition): TA_CDL3OUTSIDE
function cdl3outside(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdl3outside: inputs of different lengths'
   if (size(low) /= n) error stop 'cdl3outside: inputs of different lengths'
   if (size(close) /= n) error stop 'cdl3outside: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDL3OUTSIDE(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdl3outside', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdl3outside

!> Three Stars In The South (Pattern Recognition): TA_CDL3STARSINSOUTH
function cdl3starsinsouth(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdl3starsinsouth: inputs of different lengths'
   if (size(low) /= n) error stop 'cdl3starsinsouth: inputs of different lengths'
   if (size(close) /= n) error stop 'cdl3starsinsouth: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDL3STARSINSOUTH(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdl3starsinsouth', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdl3starsinsouth

!> Three Advancing White Soldiers (Pattern Recognition): TA_CDL3WHITESOLDIERS
function cdl3whitesoldiers(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdl3whitesoldiers: inputs of different lengths'
   if (size(low) /= n) error stop 'cdl3whitesoldiers: inputs of different lengths'
   if (size(close) /= n) error stop 'cdl3whitesoldiers: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDL3WHITESOLDIERS(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdl3whitesoldiers', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdl3whitesoldiers

!> Abandoned Baby (Pattern Recognition): TA_CDLABANDONEDBABY
function cdlabandonedbaby(open, high, low, close, penetration) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   real(dp), intent(in), optional :: penetration
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   real(dp) :: p_penetration
   n = size(open)
   if (size(high) /= n) error stop 'cdlabandonedbaby: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlabandonedbaby: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlabandonedbaby: inputs of different lengths'
   p_penetration = TA_REAL_DEFAULT
   if (present(penetration)) p_penetration = penetration
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLABANDONEDBABY(0, n - 1, open, high, low, close, p_penetration, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlabandonedbaby', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlabandonedbaby

!> Advance Block (Pattern Recognition): TA_CDLADVANCEBLOCK
function cdladvanceblock(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdladvanceblock: inputs of different lengths'
   if (size(low) /= n) error stop 'cdladvanceblock: inputs of different lengths'
   if (size(close) /= n) error stop 'cdladvanceblock: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLADVANCEBLOCK(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdladvanceblock', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdladvanceblock

!> Belt-hold (Pattern Recognition): TA_CDLBELTHOLD
function cdlbelthold(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlbelthold: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlbelthold: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlbelthold: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLBELTHOLD(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlbelthold', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlbelthold

!> Breakaway (Pattern Recognition): TA_CDLBREAKAWAY
function cdlbreakaway(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlbreakaway: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlbreakaway: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlbreakaway: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLBREAKAWAY(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlbreakaway', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlbreakaway

!> Closing Marubozu (Pattern Recognition): TA_CDLCLOSINGMARUBOZU
function cdlclosingmarubozu(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlclosingmarubozu: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlclosingmarubozu: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlclosingmarubozu: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLCLOSINGMARUBOZU(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlclosingmarubozu', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlclosingmarubozu

!> Concealing Baby Swallow (Pattern Recognition): TA_CDLCONCEALBABYSWALL
function cdlconcealbabyswall(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlconcealbabyswall: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlconcealbabyswall: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlconcealbabyswall: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLCONCEALBABYSWALL(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlconcealbabyswall', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlconcealbabyswall

!> Counterattack (Pattern Recognition): TA_CDLCOUNTERATTACK
function cdlcounterattack(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlcounterattack: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlcounterattack: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlcounterattack: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLCOUNTERATTACK(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlcounterattack', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlcounterattack

!> Dark Cloud Cover (Pattern Recognition): TA_CDLDARKCLOUDCOVER
function cdldarkcloudcover(open, high, low, close, penetration) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   real(dp), intent(in), optional :: penetration
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   real(dp) :: p_penetration
   n = size(open)
   if (size(high) /= n) error stop 'cdldarkcloudcover: inputs of different lengths'
   if (size(low) /= n) error stop 'cdldarkcloudcover: inputs of different lengths'
   if (size(close) /= n) error stop 'cdldarkcloudcover: inputs of different lengths'
   p_penetration = TA_REAL_DEFAULT
   if (present(penetration)) p_penetration = penetration
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLDARKCLOUDCOVER(0, n - 1, open, high, low, close, p_penetration, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdldarkcloudcover', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdldarkcloudcover

!> Doji (Pattern Recognition): TA_CDLDOJI
function cdldoji(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdldoji: inputs of different lengths'
   if (size(low) /= n) error stop 'cdldoji: inputs of different lengths'
   if (size(close) /= n) error stop 'cdldoji: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLDOJI(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdldoji', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdldoji

!> Doji Star (Pattern Recognition): TA_CDLDOJISTAR
function cdldojistar(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdldojistar: inputs of different lengths'
   if (size(low) /= n) error stop 'cdldojistar: inputs of different lengths'
   if (size(close) /= n) error stop 'cdldojistar: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLDOJISTAR(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdldojistar', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdldojistar

!> Dragonfly Doji (Pattern Recognition): TA_CDLDRAGONFLYDOJI
function cdldragonflydoji(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdldragonflydoji: inputs of different lengths'
   if (size(low) /= n) error stop 'cdldragonflydoji: inputs of different lengths'
   if (size(close) /= n) error stop 'cdldragonflydoji: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLDRAGONFLYDOJI(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdldragonflydoji', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdldragonflydoji

!> Engulfing Pattern (Pattern Recognition): TA_CDLENGULFING
function cdlengulfing(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlengulfing: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlengulfing: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlengulfing: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLENGULFING(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlengulfing', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlengulfing

!> Evening Doji Star (Pattern Recognition): TA_CDLEVENINGDOJISTAR
function cdleveningdojistar(open, high, low, close, penetration) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   real(dp), intent(in), optional :: penetration
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   real(dp) :: p_penetration
   n = size(open)
   if (size(high) /= n) error stop 'cdleveningdojistar: inputs of different lengths'
   if (size(low) /= n) error stop 'cdleveningdojistar: inputs of different lengths'
   if (size(close) /= n) error stop 'cdleveningdojistar: inputs of different lengths'
   p_penetration = TA_REAL_DEFAULT
   if (present(penetration)) p_penetration = penetration
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLEVENINGDOJISTAR(0, n - 1, open, high, low, close, p_penetration, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdleveningdojistar', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdleveningdojistar

!> Evening Star (Pattern Recognition): TA_CDLEVENINGSTAR
function cdleveningstar(open, high, low, close, penetration) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   real(dp), intent(in), optional :: penetration
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   real(dp) :: p_penetration
   n = size(open)
   if (size(high) /= n) error stop 'cdleveningstar: inputs of different lengths'
   if (size(low) /= n) error stop 'cdleveningstar: inputs of different lengths'
   if (size(close) /= n) error stop 'cdleveningstar: inputs of different lengths'
   p_penetration = TA_REAL_DEFAULT
   if (present(penetration)) p_penetration = penetration
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLEVENINGSTAR(0, n - 1, open, high, low, close, p_penetration, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdleveningstar', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdleveningstar

!> Up/Down-gap side-by-side white lines (Pattern Recognition): TA_CDLGAPSIDESIDEWHITE
function cdlgapsidesidewhite(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlgapsidesidewhite: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlgapsidesidewhite: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlgapsidesidewhite: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLGAPSIDESIDEWHITE(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlgapsidesidewhite', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlgapsidesidewhite

!> Gravestone Doji (Pattern Recognition): TA_CDLGRAVESTONEDOJI
function cdlgravestonedoji(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlgravestonedoji: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlgravestonedoji: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlgravestonedoji: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLGRAVESTONEDOJI(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlgravestonedoji', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlgravestonedoji

!> Hammer (Pattern Recognition): TA_CDLHAMMER
function cdlhammer(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlhammer: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlhammer: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlhammer: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLHAMMER(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlhammer', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlhammer

!> Hanging Man (Pattern Recognition): TA_CDLHANGINGMAN
function cdlhangingman(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlhangingman: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlhangingman: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlhangingman: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLHANGINGMAN(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlhangingman', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlhangingman

!> Harami Pattern (Pattern Recognition): TA_CDLHARAMI
function cdlharami(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlharami: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlharami: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlharami: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLHARAMI(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlharami', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlharami

!> Harami Cross Pattern (Pattern Recognition): TA_CDLHARAMICROSS
function cdlharamicross(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlharamicross: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlharamicross: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlharamicross: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLHARAMICROSS(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlharamicross', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlharamicross

!> High-Wave Candle (Pattern Recognition): TA_CDLHIGHWAVE
function cdlhighwave(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlhighwave: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlhighwave: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlhighwave: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLHIGHWAVE(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlhighwave', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlhighwave

!> Hikkake Pattern (Pattern Recognition): TA_CDLHIKKAKE
function cdlhikkake(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlhikkake: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlhikkake: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlhikkake: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLHIKKAKE(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlhikkake', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlhikkake

!> Modified Hikkake Pattern (Pattern Recognition): TA_CDLHIKKAKEMOD
function cdlhikkakemod(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlhikkakemod: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlhikkakemod: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlhikkakemod: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLHIKKAKEMOD(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlhikkakemod', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlhikkakemod

!> Homing Pigeon (Pattern Recognition): TA_CDLHOMINGPIGEON
function cdlhomingpigeon(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlhomingpigeon: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlhomingpigeon: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlhomingpigeon: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLHOMINGPIGEON(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlhomingpigeon', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlhomingpigeon

!> Identical Three Crows (Pattern Recognition): TA_CDLIDENTICAL3CROWS
function cdlidentical3crows(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlidentical3crows: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlidentical3crows: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlidentical3crows: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLIDENTICAL3CROWS(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlidentical3crows', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlidentical3crows

!> In-Neck Pattern (Pattern Recognition): TA_CDLINNECK
function cdlinneck(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlinneck: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlinneck: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlinneck: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLINNECK(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlinneck', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlinneck

!> Inverted Hammer (Pattern Recognition): TA_CDLINVERTEDHAMMER
function cdlinvertedhammer(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlinvertedhammer: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlinvertedhammer: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlinvertedhammer: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLINVERTEDHAMMER(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlinvertedhammer', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlinvertedhammer

!> Kicking (Pattern Recognition): TA_CDLKICKING
function cdlkicking(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlkicking: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlkicking: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlkicking: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLKICKING(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlkicking', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlkicking

!> Kicking - bull/bear determined by the longer marubozu (Pattern Recognition): TA_CDLKICKINGBYLENGTH
function cdlkickingbylength(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlkickingbylength: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlkickingbylength: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlkickingbylength: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLKICKINGBYLENGTH(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlkickingbylength', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlkickingbylength

!> Ladder Bottom (Pattern Recognition): TA_CDLLADDERBOTTOM
function cdlladderbottom(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlladderbottom: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlladderbottom: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlladderbottom: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLLADDERBOTTOM(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlladderbottom', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlladderbottom

!> Long Legged Doji (Pattern Recognition): TA_CDLLONGLEGGEDDOJI
function cdllongleggeddoji(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdllongleggeddoji: inputs of different lengths'
   if (size(low) /= n) error stop 'cdllongleggeddoji: inputs of different lengths'
   if (size(close) /= n) error stop 'cdllongleggeddoji: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLLONGLEGGEDDOJI(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdllongleggeddoji', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdllongleggeddoji

!> Long Line Candle (Pattern Recognition): TA_CDLLONGLINE
function cdllongline(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdllongline: inputs of different lengths'
   if (size(low) /= n) error stop 'cdllongline: inputs of different lengths'
   if (size(close) /= n) error stop 'cdllongline: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLLONGLINE(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdllongline', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdllongline

!> Marubozu (Pattern Recognition): TA_CDLMARUBOZU
function cdlmarubozu(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlmarubozu: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlmarubozu: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlmarubozu: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLMARUBOZU(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlmarubozu', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlmarubozu

!> Matching Low (Pattern Recognition): TA_CDLMATCHINGLOW
function cdlmatchinglow(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlmatchinglow: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlmatchinglow: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlmatchinglow: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLMATCHINGLOW(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlmatchinglow', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlmatchinglow

!> Mat Hold (Pattern Recognition): TA_CDLMATHOLD
function cdlmathold(open, high, low, close, penetration) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   real(dp), intent(in), optional :: penetration
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   real(dp) :: p_penetration
   n = size(open)
   if (size(high) /= n) error stop 'cdlmathold: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlmathold: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlmathold: inputs of different lengths'
   p_penetration = TA_REAL_DEFAULT
   if (present(penetration)) p_penetration = penetration
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLMATHOLD(0, n - 1, open, high, low, close, p_penetration, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlmathold', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlmathold

!> Morning Doji Star (Pattern Recognition): TA_CDLMORNINGDOJISTAR
function cdlmorningdojistar(open, high, low, close, penetration) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   real(dp), intent(in), optional :: penetration
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   real(dp) :: p_penetration
   n = size(open)
   if (size(high) /= n) error stop 'cdlmorningdojistar: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlmorningdojistar: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlmorningdojistar: inputs of different lengths'
   p_penetration = TA_REAL_DEFAULT
   if (present(penetration)) p_penetration = penetration
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLMORNINGDOJISTAR(0, n - 1, open, high, low, close, p_penetration, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlmorningdojistar', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlmorningdojistar

!> Morning Star (Pattern Recognition): TA_CDLMORNINGSTAR
function cdlmorningstar(open, high, low, close, penetration) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   real(dp), intent(in), optional :: penetration
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   real(dp) :: p_penetration
   n = size(open)
   if (size(high) /= n) error stop 'cdlmorningstar: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlmorningstar: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlmorningstar: inputs of different lengths'
   p_penetration = TA_REAL_DEFAULT
   if (present(penetration)) p_penetration = penetration
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLMORNINGSTAR(0, n - 1, open, high, low, close, p_penetration, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlmorningstar', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlmorningstar

!> On-Neck Pattern (Pattern Recognition): TA_CDLONNECK
function cdlonneck(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlonneck: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlonneck: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlonneck: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLONNECK(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlonneck', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlonneck

!> Piercing Pattern (Pattern Recognition): TA_CDLPIERCING
function cdlpiercing(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlpiercing: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlpiercing: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlpiercing: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLPIERCING(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlpiercing', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlpiercing

!> Rickshaw Man (Pattern Recognition): TA_CDLRICKSHAWMAN
function cdlrickshawman(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlrickshawman: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlrickshawman: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlrickshawman: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLRICKSHAWMAN(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlrickshawman', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlrickshawman

!> Rising/Falling Three Methods (Pattern Recognition): TA_CDLRISEFALL3METHODS
function cdlrisefall3methods(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlrisefall3methods: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlrisefall3methods: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlrisefall3methods: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLRISEFALL3METHODS(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlrisefall3methods', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlrisefall3methods

!> Separating Lines (Pattern Recognition): TA_CDLSEPARATINGLINES
function cdlseparatinglines(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlseparatinglines: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlseparatinglines: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlseparatinglines: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLSEPARATINGLINES(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlseparatinglines', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlseparatinglines

!> Shooting Star (Pattern Recognition): TA_CDLSHOOTINGSTAR
function cdlshootingstar(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlshootingstar: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlshootingstar: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlshootingstar: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLSHOOTINGSTAR(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlshootingstar', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlshootingstar

!> Short Line Candle (Pattern Recognition): TA_CDLSHORTLINE
function cdlshortline(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlshortline: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlshortline: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlshortline: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLSHORTLINE(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlshortline', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlshortline

!> Spinning Top (Pattern Recognition): TA_CDLSPINNINGTOP
function cdlspinningtop(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlspinningtop: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlspinningtop: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlspinningtop: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLSPINNINGTOP(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlspinningtop', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlspinningtop

!> Stalled Pattern (Pattern Recognition): TA_CDLSTALLEDPATTERN
function cdlstalledpattern(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlstalledpattern: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlstalledpattern: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlstalledpattern: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLSTALLEDPATTERN(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlstalledpattern', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlstalledpattern

!> Stick Sandwich (Pattern Recognition): TA_CDLSTICKSANDWICH
function cdlsticksandwich(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlsticksandwich: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlsticksandwich: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlsticksandwich: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLSTICKSANDWICH(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlsticksandwich', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlsticksandwich

!> Takuri (Dragonfly Doji with very long lower shadow) (Pattern Recognition): TA_CDLTAKURI
function cdltakuri(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdltakuri: inputs of different lengths'
   if (size(low) /= n) error stop 'cdltakuri: inputs of different lengths'
   if (size(close) /= n) error stop 'cdltakuri: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLTAKURI(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdltakuri', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdltakuri

!> Tasuki Gap (Pattern Recognition): TA_CDLTASUKIGAP
function cdltasukigap(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdltasukigap: inputs of different lengths'
   if (size(low) /= n) error stop 'cdltasukigap: inputs of different lengths'
   if (size(close) /= n) error stop 'cdltasukigap: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLTASUKIGAP(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdltasukigap', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdltasukigap

!> Thrusting Pattern (Pattern Recognition): TA_CDLTHRUSTING
function cdlthrusting(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlthrusting: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlthrusting: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlthrusting: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLTHRUSTING(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlthrusting', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlthrusting

!> Tristar Pattern (Pattern Recognition): TA_CDLTRISTAR
function cdltristar(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdltristar: inputs of different lengths'
   if (size(low) /= n) error stop 'cdltristar: inputs of different lengths'
   if (size(close) /= n) error stop 'cdltristar: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLTRISTAR(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdltristar', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdltristar

!> Unique 3 River (Pattern Recognition): TA_CDLUNIQUE3RIVER
function cdlunique3river(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlunique3river: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlunique3river: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlunique3river: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLUNIQUE3RIVER(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlunique3river', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlunique3river

!> Upside Gap Two Crows (Pattern Recognition): TA_CDLUPSIDEGAP2CROWS
function cdlupsidegap2crows(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlupsidegap2crows: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlupsidegap2crows: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlupsidegap2crows: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLUPSIDEGAP2CROWS(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlupsidegap2crows', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlupsidegap2crows

!> Upside/Downside Gap Three Methods (Pattern Recognition): TA_CDLXSIDEGAP3METHODS
function cdlxsidegap3methods(open, high, low, close) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   integer :: out(size(open))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'cdlxsidegap3methods: inputs of different lengths'
   if (size(low) /= n) error stop 'cdlxsidegap3methods: inputs of different lengths'
   if (size(close) /= n) error stop 'cdlxsidegap3methods: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_CDLXSIDEGAP3METHODS(0, n - 1, open, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cdlxsidegap3methods', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cdlxsidegap3methods

!> Chandelier Exit (Overlap Studies): TA_CE
subroutine ce(high, low, close, reallong, realshort, timeperiod, multiplier)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: reallong(:)
   real(dp), allocatable, intent(out) :: realshort(:)
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: multiplier
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_multiplier
   n = size(high)
   if (size(low) /= n) error stop 'ce: inputs of different lengths'
   if (size(close) /= n) error stop 'ce: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_multiplier = TA_REAL_DEFAULT
   if (present(multiplier)) p_multiplier = multiplier
   allocate (t0(0:max(n, 1) - 1))
   allocate (reallong(n))
   reallong = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (realshort(n))
   realshort = nan_value()
   if (n == 0) return
   ret = TA_CE(0, n - 1, high, low, close, p_timeperiod, p_multiplier, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('ce', ret)
   if (nb > 0) reallong(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) realshort(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine ce

!> Vector Ceil (Math Transform): TA_CEIL
function ceil(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_CEIL(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ceil', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ceil

!> Center of Gravity Oscillator (Momentum Indicators): TA_CG
function cg(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_CG(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cg', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cg

!> Choppiness Index (Momentum Indicators): TA_CHOP
function chop(high, low, close, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'chop: inputs of different lengths'
   if (size(close) /= n) error stop 'chop: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_CHOP(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('chop', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function chop

!> Choppiness Index (True Range Box) (Momentum Indicators): TA_CHOPTR
function choptr(high, low, close, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'choptr: inputs of different lengths'
   if (size(close) /= n) error stop 'choptr: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_CHOPTR(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('choptr', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function choptr

!> Chande Kroll Stop (Overlap Studies): TA_CKSP
subroutine cksp(high, low, close, highstop, lowstop, timeperiod, multiplier, stopperiod)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: highstop(:)
   real(dp), allocatable, intent(out) :: lowstop(:)
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: multiplier
   integer, intent(in), optional :: stopperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_multiplier
   integer :: p_stopperiod
   n = size(high)
   if (size(low) /= n) error stop 'cksp: inputs of different lengths'
   if (size(close) /= n) error stop 'cksp: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_multiplier = TA_REAL_DEFAULT
   if (present(multiplier)) p_multiplier = multiplier
   p_stopperiod = TA_INTEGER_DEFAULT
   if (present(stopperiod)) p_stopperiod = stopperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (highstop(n))
   highstop = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (lowstop(n))
   lowstop = nan_value()
   if (n == 0) return
   ret = TA_CKSP(0, n - 1, high, low, close, p_timeperiod, p_multiplier, p_stopperiod, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('cksp', ret)
   if (nb > 0) highstop(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) lowstop(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine cksp

!> Chaikin Money Flow (Volume Indicators): TA_CMF
function cmf(high, low, close, volume, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'cmf: inputs of different lengths'
   if (size(close) /= n) error stop 'cmf: inputs of different lengths'
   if (size(volume) /= n) error stop 'cmf: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_CMF(0, n - 1, high, low, close, volume, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cmf', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cmf

!> Chande Momentum Oscillator (Momentum Indicators): TA_CMO
function cmo(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_CMO(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cmo', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cmo

!> Chande Momentum Oscillator (Unsmoothed) (Momentum Indicators): TA_CMOU
function cmou(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_CMOU(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cmou', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cmou

!> Coppock Curve (Momentum Indicators): TA_COPPOCK
function coppock(real, wmaperiod, roc1period, roc2period) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: wmaperiod
   integer, intent(in), optional :: roc1period
   integer, intent(in), optional :: roc2period
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_wmaperiod
   integer :: p_roc1period
   integer :: p_roc2period
   n = size(real)
   p_wmaperiod = TA_INTEGER_DEFAULT
   if (present(wmaperiod)) p_wmaperiod = wmaperiod
   p_roc1period = TA_INTEGER_DEFAULT
   if (present(roc1period)) p_roc1period = roc1period
   p_roc2period = TA_INTEGER_DEFAULT
   if (present(roc2period)) p_roc2period = roc2period
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_COPPOCK(0, n - 1, real, p_wmaperiod, p_roc1period, p_roc2period, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('coppock', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function coppock

!> Pearson's Correlation Coefficient (r) (Statistic Functions): TA_CORREL
function correl(real0, real1, timeperiod) result(out)
   real(dp), intent(in) :: real0(:)
   real(dp), intent(in) :: real1(:)
   real(dp) :: out(size(real0))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real0)
   if (size(real1) /= n) error stop 'correl: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_CORREL(0, n - 1, real0, real1, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('correl', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function correl

!> Vector Trigonometric Cos (Math Transform): TA_COS
function cos_ta(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_COS(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cos_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cos_ta

!> Vector Trigonometric Cosh (Math Transform): TA_COSH
function cosh_ta(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_COSH(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cosh_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cosh_ta

!> Central Pivot Range (Overlap Studies): TA_CPR
subroutine cpr(high, low, close, realupperband, realmiddleband, reallowerband)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: realupperband(:)
   real(dp), allocatable, intent(out) :: realmiddleband(:)
   real(dp), allocatable, intent(out) :: reallowerband(:)
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   integer :: n, beg, nb, ret
   n = size(high)
   if (size(low) /= n) error stop 'cpr: inputs of different lengths'
   if (size(close) /= n) error stop 'cpr: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   allocate (realupperband(n))
   realupperband = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (realmiddleband(n))
   realmiddleband = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (reallowerband(n))
   reallowerband = nan_value()
   if (n == 0) return
   ret = TA_CPR(0, n - 1, high, low, close, beg, nb, t0, t1, t2)
   if (ret /= TA_SUCCESS) call ta_fail('cpr', ret)
   if (nb > 0) realupperband(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) realmiddleband(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) reallowerband(beg + 1:beg + nb) = t2(0:nb - 1)
end subroutine cpr

!> Connors Relative Strength Index (Momentum Indicators): TA_CRSI
function crsi(real, timeperiod, streakperiod, rankperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   integer, intent(in), optional :: streakperiod
   integer, intent(in), optional :: rankperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   integer :: p_streakperiod
   integer :: p_rankperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_streakperiod = TA_INTEGER_DEFAULT
   if (present(streakperiod)) p_streakperiod = streakperiod
   p_rankperiod = TA_INTEGER_DEFAULT
   if (present(rankperiod)) p_rankperiod = rankperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_CRSI(0, n - 1, real, p_timeperiod, p_streakperiod, p_rankperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('crsi', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function crsi

!> Correlation Trend Indicator (Momentum Indicators): TA_CTI
function cti(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_CTI(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cti', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cti

!> Cumulative Sum (Math Operators): TA_CUMSUM
function cumsum(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_CUMSUM(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cumsum', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cumsum

!> Chaikin's Volatility (Volatility Indicators): TA_CVI
function cvi(high, low, timeperiod, rocperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   integer, intent(in), optional :: rocperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   integer :: p_rocperiod
   n = size(high)
   if (size(low) /= n) error stop 'cvi: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_rocperiod = TA_INTEGER_DEFAULT
   if (present(rocperiod)) p_rocperiod = rocperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_CVI(0, n - 1, high, low, p_timeperiod, p_rocperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('cvi', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function cvi

!> Double Exponential Moving Average (Overlap Studies): TA_DEMA
function dema(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_DEMA(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('dema', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function dema

!> Disparity Index (Momentum Indicators): TA_DISPARITY
function disparity(real, timeperiod, matype) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   integer, intent(in), optional :: matype
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   integer :: p_matype
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_matype = TA_INTEGER_DEFAULT
   if (present(matype)) p_matype = matype
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_DISPARITY(0, n - 1, real, p_timeperiod, p_matype, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('disparity', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function disparity

!> Vector Arithmetic Div (Math Operators): TA_DIV
function div(real0, real1) result(out)
   real(dp), intent(in) :: real0(:)
   real(dp), intent(in) :: real1(:)
   real(dp) :: out(size(real0))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real0)
   if (size(real1) /= n) error stop 'div: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_DIV(0, n - 1, real0, real1, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('div', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function div

!> Donchian Channels (Overlap Studies): TA_DONCHIAN
subroutine donchian(high, low, realupperband, realmiddleband, reallowerband, timeperiod)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), allocatable, intent(out) :: realupperband(:)
   real(dp), allocatable, intent(out) :: realmiddleband(:)
   real(dp), allocatable, intent(out) :: reallowerband(:)
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'donchian: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (realupperband(n))
   realupperband = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (realmiddleband(n))
   realmiddleband = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (reallowerband(n))
   reallowerband = nan_value()
   if (n == 0) return
   ret = TA_DONCHIAN(0, n - 1, high, low, p_timeperiod, beg, nb, t0, t1, t2)
   if (ret /= TA_SUCCESS) call ta_fail('donchian', ret)
   if (nb > 0) realupperband(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) realmiddleband(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) reallowerband(beg + 1:beg + nb) = t2(0:nb - 1)
end subroutine donchian

!> Derivative Oscillator (Momentum Indicators): TA_DOSC
function dosc(real, timeperiod, firstperiod, secondperiod, signalperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   integer, intent(in), optional :: firstperiod
   integer, intent(in), optional :: secondperiod
   integer, intent(in), optional :: signalperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   integer :: p_firstperiod
   integer :: p_secondperiod
   integer :: p_signalperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_firstperiod = TA_INTEGER_DEFAULT
   if (present(firstperiod)) p_firstperiod = firstperiod
   p_secondperiod = TA_INTEGER_DEFAULT
   if (present(secondperiod)) p_secondperiod = secondperiod
   p_signalperiod = TA_INTEGER_DEFAULT
   if (present(signalperiod)) p_signalperiod = signalperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_DOSC(0, n - 1, real, p_timeperiod, p_firstperiod, p_secondperiod, p_signalperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('dosc', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function dosc

!> Detrended Price Oscillator (Momentum Indicators): TA_DPO
function dpo(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_DPO(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('dpo', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function dpo

!> Directional Movement Index (Momentum Indicators): TA_DX
function dx(high, low, close, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'dx: inputs of different lengths'
   if (size(close) /= n) error stop 'dx: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_DX(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('dx', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function dx

!> Elder's Force Index (Volume Indicators): TA_EFI
function efi(close, volume, timeperiod) result(out)
   real(dp), intent(in) :: close(:)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(close))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(close)
   if (size(volume) /= n) error stop 'efi: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_EFI(0, n - 1, close, volume, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('efi', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function efi

!> Exponential Moving Average (Overlap Studies): TA_EMA
function ema(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_EMA(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ema', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ema

!> Arms Ease of Movement (Volume Indicators): TA_EMV
function emv(high, low, volume, timeperiod, volumedivisor) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: volumedivisor
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_volumedivisor
   n = size(high)
   if (size(low) /= n) error stop 'emv: inputs of different lengths'
   if (size(volume) /= n) error stop 'emv: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_volumedivisor = TA_REAL_DEFAULT
   if (present(volumedivisor)) p_volumedivisor = volumedivisor
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_EMV(0, n - 1, high, low, volume, p_timeperiod, p_volumedivisor, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('emv', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function emv

!> Kaufman Efficiency Ratio (Momentum Indicators): TA_ER
function er(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ER(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('er', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function er

!> Elder Ray Index (Bull Power / Bear Power) (Momentum Indicators): TA_ERI
subroutine eri(high, low, close, bullpower, bearpower, timeperiod)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: bullpower(:)
   real(dp), allocatable, intent(out) :: bearpower(:)
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'eri: inputs of different lengths'
   if (size(close) /= n) error stop 'eri: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (bullpower(n))
   bullpower = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (bearpower(n))
   bearpower = nan_value()
   if (n == 0) return
   ret = TA_ERI(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('eri', ret)
   if (nb > 0) bullpower(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) bearpower(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine eri

!> Vector Arithmetic Exp (Math Transform): TA_EXP
function exp_ta(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_EXP(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('exp_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function exp_ta

!> Fisher Transform (Momentum Indicators): TA_FISHER
subroutine fisher(high, low, fisher_out, trigger, timeperiod)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), allocatable, intent(out) :: fisher_out(:)
   real(dp), allocatable, intent(out) :: trigger(:)
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'fisher: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (fisher_out(n))
   fisher_out = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (trigger(n))
   trigger = nan_value()
   if (n == 0) return
   ret = TA_FISHER(0, n - 1, high, low, p_timeperiod, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('fisher', ret)
   if (nb > 0) fisher_out(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) trigger(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine fisher

!> Vector Floor (Math Transform): TA_FLOOR
function floor_ta(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_FLOOR(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('floor_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function floor_ta

!> Forecast Oscillator (Momentum Indicators): TA_FOSC
function fosc(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_FOSC(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('fosc', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function fosc

!> Williams Fractal (Momentum Indicators): TA_FRACTAL
subroutine fractal(high, low, swinghigh, swinglow, leftbars, rightbars)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   integer, allocatable, intent(out) :: swinghigh(:)
   integer, allocatable, intent(out) :: swinglow(:)
   integer, intent(in), optional :: leftbars
   integer, intent(in), optional :: rightbars
   integer, allocatable :: t0(:)
   integer, allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_leftbars
   integer :: p_rightbars
   n = size(high)
   if (size(low) /= n) error stop 'fractal: inputs of different lengths'
   p_leftbars = TA_INTEGER_DEFAULT
   if (present(leftbars)) p_leftbars = leftbars
   p_rightbars = TA_INTEGER_DEFAULT
   if (present(rightbars)) p_rightbars = rightbars
   allocate (t0(0:max(n, 1) - 1))
   allocate (swinghigh(n))
   swinghigh = 0
   allocate (t1(0:max(n, 1) - 1))
   allocate (swinglow(n))
   swinglow = 0
   if (n == 0) return
   ret = TA_FRACTAL(0, n - 1, high, low, p_leftbars, p_rightbars, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('fractal', ret)
   if (nb > 0) swinghigh(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) swinglow(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine fractal

!> Fractal Adaptive Moving Average (Overlap Studies): TA_FRAMA
function frama(high, low, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'frama: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_FRAMA(0, n - 1, high, low, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('frama', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function frama

!> Gator Oscillator (Momentum Indicators): TA_GATOR
subroutine gator(high, low, upper, lower, jawperiod, jawshift, teethperiod, teethshift, lipsperiod, lipsshift)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), allocatable, intent(out) :: upper(:)
   real(dp), allocatable, intent(out) :: lower(:)
   integer, intent(in), optional :: jawperiod
   integer, intent(in), optional :: jawshift
   integer, intent(in), optional :: teethperiod
   integer, intent(in), optional :: teethshift
   integer, intent(in), optional :: lipsperiod
   integer, intent(in), optional :: lipsshift
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_jawperiod
   integer :: p_jawshift
   integer :: p_teethperiod
   integer :: p_teethshift
   integer :: p_lipsperiod
   integer :: p_lipsshift
   n = size(high)
   if (size(low) /= n) error stop 'gator: inputs of different lengths'
   p_jawperiod = TA_INTEGER_DEFAULT
   if (present(jawperiod)) p_jawperiod = jawperiod
   p_jawshift = TA_INTEGER_DEFAULT
   if (present(jawshift)) p_jawshift = jawshift
   p_teethperiod = TA_INTEGER_DEFAULT
   if (present(teethperiod)) p_teethperiod = teethperiod
   p_teethshift = TA_INTEGER_DEFAULT
   if (present(teethshift)) p_teethshift = teethshift
   p_lipsperiod = TA_INTEGER_DEFAULT
   if (present(lipsperiod)) p_lipsperiod = lipsperiod
   p_lipsshift = TA_INTEGER_DEFAULT
   if (present(lipsshift)) p_lipsshift = lipsshift
   allocate (t0(0:max(n, 1) - 1))
   allocate (upper(n))
   upper = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (lower(n))
   lower = nan_value()
   if (n == 0) return
   ret = TA_GATOR(0, n - 1, high, low, p_jawperiod, p_jawshift, p_teethperiod, p_teethshift, p_lipsperiod, &
   p_lipsshift, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('gator', ret)
   if (nb > 0) upper(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) lower(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine gator

!> Heikin-Ashi Candles (Price Transform): TA_HA
subroutine ha(open, high, low, close, haopen, hahigh, halow, haclose)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: haopen(:)
   real(dp), allocatable, intent(out) :: hahigh(:)
   real(dp), allocatable, intent(out) :: halow(:)
   real(dp), allocatable, intent(out) :: haclose(:)
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   real(dp), allocatable :: t3(:)
   integer :: n, beg, nb, ret
   n = size(open)
   if (size(high) /= n) error stop 'ha: inputs of different lengths'
   if (size(low) /= n) error stop 'ha: inputs of different lengths'
   if (size(close) /= n) error stop 'ha: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   allocate (haopen(n))
   haopen = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (hahigh(n))
   hahigh = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (halow(n))
   halow = nan_value()
   allocate (t3(0:max(n, 1) - 1))
   allocate (haclose(n))
   haclose = nan_value()
   if (n == 0) return
   ret = TA_HA(0, n - 1, open, high, low, close, beg, nb, t0, t1, t2, t3)
   if (ret /= TA_SUCCESS) call ta_fail('ha', ret)
   if (nb > 0) haopen(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) hahigh(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) halow(beg + 1:beg + nb) = t2(0:nb - 1)
   if (nb > 0) haclose(beg + 1:beg + nb) = t3(0:nb - 1)
end subroutine ha

!> Hull Moving Average (Overlap Studies): TA_HMA
function hma(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_HMA(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('hma', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function hma

!> Hilbert Transform - Dominant Cycle Period (Cycle Indicators): TA_HT_DCPERIOD
function ht_dcperiod(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_HT_DCPERIOD(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ht_dcperiod', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ht_dcperiod

!> Hilbert Transform - Dominant Cycle Phase (Cycle Indicators): TA_HT_DCPHASE
function ht_dcphase(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_HT_DCPHASE(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ht_dcphase', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ht_dcphase

!> Hilbert Transform - Phasor Components (Cycle Indicators): TA_HT_PHASOR
subroutine ht_phasor(real, inphase, quadrature)
   real(dp), intent(in) :: real(:)
   real(dp), allocatable, intent(out) :: inphase(:)
   real(dp), allocatable, intent(out) :: quadrature(:)
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   allocate (inphase(n))
   inphase = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (quadrature(n))
   quadrature = nan_value()
   if (n == 0) return
   ret = TA_HT_PHASOR(0, n - 1, real, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('ht_phasor', ret)
   if (nb > 0) inphase(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) quadrature(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine ht_phasor

!> Hilbert Transform - SineWave (Cycle Indicators): TA_HT_SINE
subroutine ht_sine(real, sine, leadsine)
   real(dp), intent(in) :: real(:)
   real(dp), allocatable, intent(out) :: sine(:)
   real(dp), allocatable, intent(out) :: leadsine(:)
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   allocate (sine(n))
   sine = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (leadsine(n))
   leadsine = nan_value()
   if (n == 0) return
   ret = TA_HT_SINE(0, n - 1, real, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('ht_sine', ret)
   if (nb > 0) sine(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) leadsine(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine ht_sine

!> Hilbert Transform - Instantaneous Trendline (Overlap Studies): TA_HT_TRENDLINE
function ht_trendline(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_HT_TRENDLINE(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ht_trendline', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ht_trendline

!> Hilbert Transform - Trend vs Cycle Mode (Cycle Indicators): TA_HT_TRENDMODE
function ht_trendmode(real) result(out)
   real(dp), intent(in) :: real(:)
   integer :: out(size(real))
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_HT_TRENDMODE(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ht_trendmode', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ht_trendmode

!> Historical Volatility (Volatility Indicators): TA_HV
function hv(real, timeperiod, annualization) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: annualization
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_annualization
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_annualization = TA_REAL_DEFAULT
   if (present(annualization)) p_annualization = annualization
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_HV(0, n - 1, real, p_timeperiod, p_annualization, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('hv', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function hv

!> Internal Bar Strength (Momentum Indicators): TA_IBS
function ibs(high, low, close) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(high)
   if (size(low) /= n) error stop 'ibs: inputs of different lengths'
   if (size(close) /= n) error stop 'ibs: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_IBS(0, n - 1, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ibs', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ibs

!> Ichimoku Kinko Hyo (Overlap Studies): TA_ICHIMOKU
subroutine ichimoku(high, low, tenkansen, kijunsen, senkouspana, senkouspanb, tenkanperiod, kijunperiod, &
   senkoubperiod)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), allocatable, intent(out) :: tenkansen(:)
   real(dp), allocatable, intent(out) :: kijunsen(:)
   real(dp), allocatable, intent(out) :: senkouspana(:)
   real(dp), allocatable, intent(out) :: senkouspanb(:)
   integer, intent(in), optional :: tenkanperiod
   integer, intent(in), optional :: kijunperiod
   integer, intent(in), optional :: senkoubperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   real(dp), allocatable :: t3(:)
   integer :: n, beg, nb, ret
   integer :: p_tenkanperiod
   integer :: p_kijunperiod
   integer :: p_senkoubperiod
   n = size(high)
   if (size(low) /= n) error stop 'ichimoku: inputs of different lengths'
   p_tenkanperiod = TA_INTEGER_DEFAULT
   if (present(tenkanperiod)) p_tenkanperiod = tenkanperiod
   p_kijunperiod = TA_INTEGER_DEFAULT
   if (present(kijunperiod)) p_kijunperiod = kijunperiod
   p_senkoubperiod = TA_INTEGER_DEFAULT
   if (present(senkoubperiod)) p_senkoubperiod = senkoubperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (tenkansen(n))
   tenkansen = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (kijunsen(n))
   kijunsen = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (senkouspana(n))
   senkouspana = nan_value()
   allocate (t3(0:max(n, 1) - 1))
   allocate (senkouspanb(n))
   senkouspanb = nan_value()
   if (n == 0) return
   ret = TA_ICHIMOKU(0, n - 1, high, low, p_tenkanperiod, p_kijunperiod, p_senkoubperiod, beg, nb, t0, t1, &
   t2, t3)
   if (ret /= TA_SUCCESS) call ta_fail('ichimoku', ret)
   if (nb > 0) tenkansen(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) kijunsen(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) senkouspana(beg + 1:beg + nb) = t2(0:nb - 1)
   if (nb > 0) senkouspanb(beg + 1:beg + nb) = t3(0:nb - 1)
end subroutine ichimoku

!> Intraday Momentum Index (Momentum Indicators): TA_IMI
function imi(open, close, timeperiod) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(open))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(open)
   if (size(close) /= n) error stop 'imi: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_IMI(0, n - 1, open, close, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('imi', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function imi

!> Kaufman Adaptive Moving Average (Overlap Studies): TA_KAMA
function kama(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_KAMA(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('kama', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function kama

!> Keltner Channels (Overlap Studies): TA_KC
subroutine kc(high, low, close, realupperband, realmiddleband, reallowerband, timeperiod, atrperiod, nbdev)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: realupperband(:)
   real(dp), allocatable, intent(out) :: realmiddleband(:)
   real(dp), allocatable, intent(out) :: reallowerband(:)
   integer, intent(in), optional :: timeperiod
   integer, intent(in), optional :: atrperiod
   real(dp), intent(in), optional :: nbdev
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   integer :: p_atrperiod
   real(dp) :: p_nbdev
   n = size(high)
   if (size(low) /= n) error stop 'kc: inputs of different lengths'
   if (size(close) /= n) error stop 'kc: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_atrperiod = TA_INTEGER_DEFAULT
   if (present(atrperiod)) p_atrperiod = atrperiod
   p_nbdev = TA_REAL_DEFAULT
   if (present(nbdev)) p_nbdev = nbdev
   allocate (t0(0:max(n, 1) - 1))
   allocate (realupperband(n))
   realupperband = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (realmiddleband(n))
   realmiddleband = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (reallowerband(n))
   reallowerband = nan_value()
   if (n == 0) return
   ret = TA_KC(0, n - 1, high, low, close, p_timeperiod, p_atrperiod, p_nbdev, beg, nb, t0, t1, t2)
   if (ret /= TA_SUCCESS) call ta_fail('kc', ret)
   if (nb > 0) realupperband(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) realmiddleband(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) reallowerband(beg + 1:beg + nb) = t2(0:nb - 1)
end subroutine kc

!> KDJ Stochastic (Momentum Indicators): TA_KDJ
subroutine kdj(high, low, close, k, d, j, fastk_period, slowk_period, slowk_matype, slowd_period, &
   slowd_matype)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: k(:)
   real(dp), allocatable, intent(out) :: d(:)
   real(dp), allocatable, intent(out) :: j(:)
   integer, intent(in), optional :: fastk_period
   integer, intent(in), optional :: slowk_period
   integer, intent(in), optional :: slowk_matype
   integer, intent(in), optional :: slowd_period
   integer, intent(in), optional :: slowd_matype
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   integer :: n, beg, nb, ret
   integer :: p_fastk_period
   integer :: p_slowk_period
   integer :: p_slowk_matype
   integer :: p_slowd_period
   integer :: p_slowd_matype
   n = size(high)
   if (size(low) /= n) error stop 'kdj: inputs of different lengths'
   if (size(close) /= n) error stop 'kdj: inputs of different lengths'
   p_fastk_period = TA_INTEGER_DEFAULT
   if (present(fastk_period)) p_fastk_period = fastk_period
   p_slowk_period = TA_INTEGER_DEFAULT
   if (present(slowk_period)) p_slowk_period = slowk_period
   p_slowk_matype = TA_INTEGER_DEFAULT
   if (present(slowk_matype)) p_slowk_matype = slowk_matype
   p_slowd_period = TA_INTEGER_DEFAULT
   if (present(slowd_period)) p_slowd_period = slowd_period
   p_slowd_matype = TA_INTEGER_DEFAULT
   if (present(slowd_matype)) p_slowd_matype = slowd_matype
   allocate (t0(0:max(n, 1) - 1))
   allocate (k(n))
   k = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (d(n))
   d = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (j(n))
   j = nan_value()
   if (n == 0) return
   ret = TA_KDJ(0, n - 1, high, low, close, p_fastk_period, p_slowk_period, p_slowk_matype, p_slowd_period, &
   p_slowd_matype, beg, nb, t0, t1, t2)
   if (ret /= TA_SUCCESS) call ta_fail('kdj', ret)
   if (nb > 0) k(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) d(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) j(beg + 1:beg + nb) = t2(0:nb - 1)
end subroutine kdj

!> Know Sure Thing (Pring) (Momentum Indicators): TA_KST
subroutine kst(real, kst_out, kstsignal, roc1period, roc2period, roc3period, roc4period, sma1period, &
   sma2period, sma3period, sma4period, signalperiod)
   real(dp), intent(in) :: real(:)
   real(dp), allocatable, intent(out) :: kst_out(:)
   real(dp), allocatable, intent(out) :: kstsignal(:)
   integer, intent(in), optional :: roc1period
   integer, intent(in), optional :: roc2period
   integer, intent(in), optional :: roc3period
   integer, intent(in), optional :: roc4period
   integer, intent(in), optional :: sma1period
   integer, intent(in), optional :: sma2period
   integer, intent(in), optional :: sma3period
   integer, intent(in), optional :: sma4period
   integer, intent(in), optional :: signalperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_roc1period
   integer :: p_roc2period
   integer :: p_roc3period
   integer :: p_roc4period
   integer :: p_sma1period
   integer :: p_sma2period
   integer :: p_sma3period
   integer :: p_sma4period
   integer :: p_signalperiod
   n = size(real)
   p_roc1period = TA_INTEGER_DEFAULT
   if (present(roc1period)) p_roc1period = roc1period
   p_roc2period = TA_INTEGER_DEFAULT
   if (present(roc2period)) p_roc2period = roc2period
   p_roc3period = TA_INTEGER_DEFAULT
   if (present(roc3period)) p_roc3period = roc3period
   p_roc4period = TA_INTEGER_DEFAULT
   if (present(roc4period)) p_roc4period = roc4period
   p_sma1period = TA_INTEGER_DEFAULT
   if (present(sma1period)) p_sma1period = sma1period
   p_sma2period = TA_INTEGER_DEFAULT
   if (present(sma2period)) p_sma2period = sma2period
   p_sma3period = TA_INTEGER_DEFAULT
   if (present(sma3period)) p_sma3period = sma3period
   p_sma4period = TA_INTEGER_DEFAULT
   if (present(sma4period)) p_sma4period = sma4period
   p_signalperiod = TA_INTEGER_DEFAULT
   if (present(signalperiod)) p_signalperiod = signalperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (kst_out(n))
   kst_out = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (kstsignal(n))
   kstsignal = nan_value()
   if (n == 0) return
   ret = TA_KST(0, n - 1, real, p_roc1period, p_roc2period, p_roc3period, p_roc4period, p_sma1period, &
   p_sma2period, p_sma3period, p_sma4period, p_signalperiod, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('kst', ret)
   if (nb > 0) kst_out(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) kstsignal(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine kst

!> Know Sure Thing with controllable MA type (Momentum Indicators): TA_KSTEXT
subroutine kstext(real, kst, kstsignal, roc1period, roc2period, roc3period, roc4period, ma1period, ma2period, &
   ma3period, ma4period, signalperiod, rocmatype, signalmatype)
   real(dp), intent(in) :: real(:)
   real(dp), allocatable, intent(out) :: kst(:)
   real(dp), allocatable, intent(out) :: kstsignal(:)
   integer, intent(in), optional :: roc1period
   integer, intent(in), optional :: roc2period
   integer, intent(in), optional :: roc3period
   integer, intent(in), optional :: roc4period
   integer, intent(in), optional :: ma1period
   integer, intent(in), optional :: ma2period
   integer, intent(in), optional :: ma3period
   integer, intent(in), optional :: ma4period
   integer, intent(in), optional :: signalperiod
   integer, intent(in), optional :: rocmatype
   integer, intent(in), optional :: signalmatype
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_roc1period
   integer :: p_roc2period
   integer :: p_roc3period
   integer :: p_roc4period
   integer :: p_ma1period
   integer :: p_ma2period
   integer :: p_ma3period
   integer :: p_ma4period
   integer :: p_signalperiod
   integer :: p_rocmatype
   integer :: p_signalmatype
   n = size(real)
   p_roc1period = TA_INTEGER_DEFAULT
   if (present(roc1period)) p_roc1period = roc1period
   p_roc2period = TA_INTEGER_DEFAULT
   if (present(roc2period)) p_roc2period = roc2period
   p_roc3period = TA_INTEGER_DEFAULT
   if (present(roc3period)) p_roc3period = roc3period
   p_roc4period = TA_INTEGER_DEFAULT
   if (present(roc4period)) p_roc4period = roc4period
   p_ma1period = TA_INTEGER_DEFAULT
   if (present(ma1period)) p_ma1period = ma1period
   p_ma2period = TA_INTEGER_DEFAULT
   if (present(ma2period)) p_ma2period = ma2period
   p_ma3period = TA_INTEGER_DEFAULT
   if (present(ma3period)) p_ma3period = ma3period
   p_ma4period = TA_INTEGER_DEFAULT
   if (present(ma4period)) p_ma4period = ma4period
   p_signalperiod = TA_INTEGER_DEFAULT
   if (present(signalperiod)) p_signalperiod = signalperiod
   p_rocmatype = TA_INTEGER_DEFAULT
   if (present(rocmatype)) p_rocmatype = rocmatype
   p_signalmatype = TA_INTEGER_DEFAULT
   if (present(signalmatype)) p_signalmatype = signalmatype
   allocate (t0(0:max(n, 1) - 1))
   allocate (kst(n))
   kst = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (kstsignal(n))
   kstsignal = nan_value()
   if (n == 0) return
   ret = TA_KSTEXT(0, n - 1, real, p_roc1period, p_roc2period, p_roc3period, p_roc4period, p_ma1period, &
   p_ma2period, p_ma3period, p_ma4period, p_signalperiod, p_rocmatype, p_signalmatype, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('kstext', ret)
   if (nb > 0) kst(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) kstsignal(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine kstext

!> Rolling Excess Kurtosis (Statistic Functions): TA_KURTOSIS
function kurtosis(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_KURTOSIS(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('kurtosis', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function kurtosis

!> Klinger Volume Oscillator (Volume Indicators): TA_KVO
subroutine kvo(high, low, close, volume, kvo_out, kvosignal, fastperiod, slowperiod, signalperiod)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), intent(in) :: volume(:)
   real(dp), allocatable, intent(out) :: kvo_out(:)
   real(dp), allocatable, intent(out) :: kvosignal(:)
   integer, intent(in), optional :: fastperiod
   integer, intent(in), optional :: slowperiod
   integer, intent(in), optional :: signalperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_fastperiod
   integer :: p_slowperiod
   integer :: p_signalperiod
   n = size(high)
   if (size(low) /= n) error stop 'kvo: inputs of different lengths'
   if (size(close) /= n) error stop 'kvo: inputs of different lengths'
   if (size(volume) /= n) error stop 'kvo: inputs of different lengths'
   p_fastperiod = TA_INTEGER_DEFAULT
   if (present(fastperiod)) p_fastperiod = fastperiod
   p_slowperiod = TA_INTEGER_DEFAULT
   if (present(slowperiod)) p_slowperiod = slowperiod
   p_signalperiod = TA_INTEGER_DEFAULT
   if (present(signalperiod)) p_signalperiod = signalperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (kvo_out(n))
   kvo_out = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (kvosignal(n))
   kvosignal = nan_value()
   if (n == 0) return
   ret = TA_KVO(0, n - 1, high, low, close, volume, p_fastperiod, p_slowperiod, p_signalperiod, beg, nb, t0, &
   t1)
   if (ret /= TA_SUCCESS) call ta_fail('kvo', ret)
   if (nb > 0) kvo_out(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) kvosignal(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine kvo

!> Linear Regression (Statistic Functions): TA_LINEARREG
function linearreg(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_LINEARREG(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('linearreg', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function linearreg

!> Linear Regression Angle (Statistic Functions): TA_LINEARREG_ANGLE
function linearreg_angle(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_LINEARREG_ANGLE(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('linearreg_angle', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function linearreg_angle

!> Linear Regression Intercept (Statistic Functions): TA_LINEARREG_INTERCEPT
function linearreg_intercept(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_LINEARREG_INTERCEPT(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('linearreg_intercept', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function linearreg_intercept

!> Linear Regression Slope (Statistic Functions): TA_LINEARREG_SLOPE
function linearreg_slope(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_LINEARREG_SLOPE(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('linearreg_slope', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function linearreg_slope

!> Vector Log Natural (Math Transform): TA_LN
function ln(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_LN(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ln', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ln

!> Vector Log10 (Math Transform): TA_LOG10
function log10_ta(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_LOG10(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('log10_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function log10_ta

!> Moving average (Overlap Studies): TA_MA
function ma(real, timeperiod, matype) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   integer, intent(in), optional :: matype
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   integer :: p_matype
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_matype = TA_INTEGER_DEFAULT
   if (present(matype)) p_matype = matype
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MA(0, n - 1, real, p_timeperiod, p_matype, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ma', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ma

!> Moving Average Convergence/Divergence (Momentum Indicators): TA_MACD
subroutine macd(real, macd_out, macdsignal, macdhist, fastperiod, slowperiod, signalperiod)
   real(dp), intent(in) :: real(:)
   real(dp), allocatable, intent(out) :: macd_out(:)
   real(dp), allocatable, intent(out) :: macdsignal(:)
   real(dp), allocatable, intent(out) :: macdhist(:)
   integer, intent(in), optional :: fastperiod
   integer, intent(in), optional :: slowperiod
   integer, intent(in), optional :: signalperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   integer :: n, beg, nb, ret
   integer :: p_fastperiod
   integer :: p_slowperiod
   integer :: p_signalperiod
   n = size(real)
   p_fastperiod = TA_INTEGER_DEFAULT
   if (present(fastperiod)) p_fastperiod = fastperiod
   p_slowperiod = TA_INTEGER_DEFAULT
   if (present(slowperiod)) p_slowperiod = slowperiod
   p_signalperiod = TA_INTEGER_DEFAULT
   if (present(signalperiod)) p_signalperiod = signalperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (macd_out(n))
   macd_out = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (macdsignal(n))
   macdsignal = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (macdhist(n))
   macdhist = nan_value()
   if (n == 0) return
   ret = TA_MACD(0, n - 1, real, p_fastperiod, p_slowperiod, p_signalperiod, beg, nb, t0, t1, t2)
   if (ret /= TA_SUCCESS) call ta_fail('macd', ret)
   if (nb > 0) macd_out(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) macdsignal(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) macdhist(beg + 1:beg + nb) = t2(0:nb - 1)
end subroutine macd

!> MACD with controllable MA type (Momentum Indicators): TA_MACDEXT
subroutine macdext(real, macd, macdsignal, macdhist, fastperiod, fastmatype, slowperiod, slowmatype, &
   signalperiod, signalmatype)
   real(dp), intent(in) :: real(:)
   real(dp), allocatable, intent(out) :: macd(:)
   real(dp), allocatable, intent(out) :: macdsignal(:)
   real(dp), allocatable, intent(out) :: macdhist(:)
   integer, intent(in), optional :: fastperiod
   integer, intent(in), optional :: fastmatype
   integer, intent(in), optional :: slowperiod
   integer, intent(in), optional :: slowmatype
   integer, intent(in), optional :: signalperiod
   integer, intent(in), optional :: signalmatype
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   integer :: n, beg, nb, ret
   integer :: p_fastperiod
   integer :: p_fastmatype
   integer :: p_slowperiod
   integer :: p_slowmatype
   integer :: p_signalperiod
   integer :: p_signalmatype
   n = size(real)
   p_fastperiod = TA_INTEGER_DEFAULT
   if (present(fastperiod)) p_fastperiod = fastperiod
   p_fastmatype = TA_INTEGER_DEFAULT
   if (present(fastmatype)) p_fastmatype = fastmatype
   p_slowperiod = TA_INTEGER_DEFAULT
   if (present(slowperiod)) p_slowperiod = slowperiod
   p_slowmatype = TA_INTEGER_DEFAULT
   if (present(slowmatype)) p_slowmatype = slowmatype
   p_signalperiod = TA_INTEGER_DEFAULT
   if (present(signalperiod)) p_signalperiod = signalperiod
   p_signalmatype = TA_INTEGER_DEFAULT
   if (present(signalmatype)) p_signalmatype = signalmatype
   allocate (t0(0:max(n, 1) - 1))
   allocate (macd(n))
   macd = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (macdsignal(n))
   macdsignal = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (macdhist(n))
   macdhist = nan_value()
   if (n == 0) return
   ret = TA_MACDEXT(0, n - 1, real, p_fastperiod, p_fastmatype, p_slowperiod, p_slowmatype, p_signalperiod, &
   p_signalmatype, beg, nb, t0, t1, t2)
   if (ret /= TA_SUCCESS) call ta_fail('macdext', ret)
   if (nb > 0) macd(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) macdsignal(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) macdhist(beg + 1:beg + nb) = t2(0:nb - 1)
end subroutine macdext

!> Moving Average Convergence/Divergence Fix 12/26 (Momentum Indicators): TA_MACDFIX
subroutine macdfix(real, macd, macdsignal, macdhist, signalperiod)
   real(dp), intent(in) :: real(:)
   real(dp), allocatable, intent(out) :: macd(:)
   real(dp), allocatable, intent(out) :: macdsignal(:)
   real(dp), allocatable, intent(out) :: macdhist(:)
   integer, intent(in), optional :: signalperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   integer :: n, beg, nb, ret
   integer :: p_signalperiod
   n = size(real)
   p_signalperiod = TA_INTEGER_DEFAULT
   if (present(signalperiod)) p_signalperiod = signalperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (macd(n))
   macd = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (macdsignal(n))
   macdsignal = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (macdhist(n))
   macdhist = nan_value()
   if (n == 0) return
   ret = TA_MACDFIX(0, n - 1, real, p_signalperiod, beg, nb, t0, t1, t2)
   if (ret /= TA_SUCCESS) call ta_fail('macdfix', ret)
   if (nb > 0) macd(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) macdsignal(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) macdhist(beg + 1:beg + nb) = t2(0:nb - 1)
end subroutine macdfix

!> MACD-V, Volatility Normalised Momentum (Momentum Indicators): TA_MACDV
subroutine macdv(high, low, close, macdv_out, macdvsignal, macdvhist, fastperiod, slowperiod, signalperiod)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: macdv_out(:)
   real(dp), allocatable, intent(out) :: macdvsignal(:)
   real(dp), allocatable, intent(out) :: macdvhist(:)
   integer, intent(in), optional :: fastperiod
   integer, intent(in), optional :: slowperiod
   integer, intent(in), optional :: signalperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   integer :: n, beg, nb, ret
   integer :: p_fastperiod
   integer :: p_slowperiod
   integer :: p_signalperiod
   n = size(high)
   if (size(low) /= n) error stop 'macdv: inputs of different lengths'
   if (size(close) /= n) error stop 'macdv: inputs of different lengths'
   p_fastperiod = TA_INTEGER_DEFAULT
   if (present(fastperiod)) p_fastperiod = fastperiod
   p_slowperiod = TA_INTEGER_DEFAULT
   if (present(slowperiod)) p_slowperiod = slowperiod
   p_signalperiod = TA_INTEGER_DEFAULT
   if (present(signalperiod)) p_signalperiod = signalperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (macdv_out(n))
   macdv_out = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (macdvsignal(n))
   macdvsignal = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (macdvhist(n))
   macdvhist = nan_value()
   if (n == 0) return
   ret = TA_MACDV(0, n - 1, high, low, close, p_fastperiod, p_slowperiod, p_signalperiod, beg, nb, t0, t1, t2)
   if (ret /= TA_SUCCESS) call ta_fail('macdv', ret)
   if (nb > 0) macdv_out(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) macdvsignal(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) macdvhist(beg + 1:beg + nb) = t2(0:nb - 1)
end subroutine macdv

!> Moving Average Envelope (Overlap Studies): TA_MAENV
subroutine maenv(real, realupperband, realmiddleband, reallowerband, timeperiod, percentup, percentdn, matype)
   real(dp), intent(in) :: real(:)
   real(dp), allocatable, intent(out) :: realupperband(:)
   real(dp), allocatable, intent(out) :: realmiddleband(:)
   real(dp), allocatable, intent(out) :: reallowerband(:)
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: percentup
   real(dp), intent(in), optional :: percentdn
   integer, intent(in), optional :: matype
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   real(dp), allocatable :: t2(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_percentup
   real(dp) :: p_percentdn
   integer :: p_matype
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_percentup = TA_REAL_DEFAULT
   if (present(percentup)) p_percentup = percentup
   p_percentdn = TA_REAL_DEFAULT
   if (present(percentdn)) p_percentdn = percentdn
   p_matype = TA_INTEGER_DEFAULT
   if (present(matype)) p_matype = matype
   allocate (t0(0:max(n, 1) - 1))
   allocate (realupperband(n))
   realupperband = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (realmiddleband(n))
   realmiddleband = nan_value()
   allocate (t2(0:max(n, 1) - 1))
   allocate (reallowerband(n))
   reallowerband = nan_value()
   if (n == 0) return
   ret = TA_MAENV(0, n - 1, real, p_timeperiod, p_percentup, p_percentdn, p_matype, beg, nb, t0, t1, t2)
   if (ret /= TA_SUCCESS) call ta_fail('maenv', ret)
   if (nb > 0) realupperband(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) realmiddleband(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) reallowerband(beg + 1:beg + nb) = t2(0:nb - 1)
end subroutine maenv

!> MESA Adaptive Moving Average (Overlap Studies): TA_MAMA
subroutine mama(real, mama_out, fama, fastlimit, slowlimit)
   real(dp), intent(in) :: real(:)
   real(dp), allocatable, intent(out) :: mama_out(:)
   real(dp), allocatable, intent(out) :: fama(:)
   real(dp), intent(in), optional :: fastlimit
   real(dp), intent(in), optional :: slowlimit
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   real(dp) :: p_fastlimit
   real(dp) :: p_slowlimit
   n = size(real)
   p_fastlimit = TA_REAL_DEFAULT
   if (present(fastlimit)) p_fastlimit = fastlimit
   p_slowlimit = TA_REAL_DEFAULT
   if (present(slowlimit)) p_slowlimit = slowlimit
   allocate (t0(0:max(n, 1) - 1))
   allocate (mama_out(n))
   mama_out = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (fama(n))
   fama = nan_value()
   if (n == 0) return
   ret = TA_MAMA(0, n - 1, real, p_fastlimit, p_slowlimit, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('mama', ret)
   if (nb > 0) mama_out(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) fama(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine mama

!> Market Facilitation Index (Volume Indicators): TA_MARKETFI
function marketfi(high, low, volume) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(high))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(high)
   if (size(low) /= n) error stop 'marketfi: inputs of different lengths'
   if (size(volume) /= n) error stop 'marketfi: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MARKETFI(0, n - 1, high, low, volume, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('marketfi', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function marketfi

!> Mass Index (Volatility Indicators): TA_MASSI
function massi(high, low, fastperiod, slowperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: fastperiod
   integer, intent(in), optional :: slowperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_fastperiod
   integer :: p_slowperiod
   n = size(high)
   if (size(low) /= n) error stop 'massi: inputs of different lengths'
   p_fastperiod = TA_INTEGER_DEFAULT
   if (present(fastperiod)) p_fastperiod = fastperiod
   p_slowperiod = TA_INTEGER_DEFAULT
   if (present(slowperiod)) p_slowperiod = slowperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MASSI(0, n - 1, high, low, p_fastperiod, p_slowperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('massi', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function massi

!> Moving average with variable period (Overlap Studies): TA_MAVP
function mavp(real, periods, minperiod, maxperiod, matype) result(out)
   real(dp), intent(in) :: real(:)
   real(dp), intent(in) :: periods(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: minperiod
   integer, intent(in), optional :: maxperiod
   integer, intent(in), optional :: matype
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_minperiod
   integer :: p_maxperiod
   integer :: p_matype
   n = size(real)
   if (size(periods) /= n) error stop 'mavp: inputs of different lengths'
   p_minperiod = TA_INTEGER_DEFAULT
   if (present(minperiod)) p_minperiod = minperiod
   p_maxperiod = TA_INTEGER_DEFAULT
   if (present(maxperiod)) p_maxperiod = maxperiod
   p_matype = TA_INTEGER_DEFAULT
   if (present(matype)) p_matype = matype
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MAVP(0, n - 1, real, periods, p_minperiod, p_maxperiod, p_matype, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('mavp', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function mavp

!> Highest value over a specified period (Math Operators): TA_MAX
function max_ta(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MAX(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('max_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function max_ta

!> Rolling Maximum Drawdown (Volatility Indicators): TA_MAXDD
function maxdd(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MAXDD(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('maxdd', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function maxdd

!> Index of highest value over a specified period (Math Operators): TA_MAXINDEX
function maxindex(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   integer :: out(size(real))
   integer, intent(in), optional :: timeperiod
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_MAXINDEX(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('maxindex', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function maxindex

!> McGinley Dynamic (Overlap Studies): TA_MCGD
function mcgd(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MCGD(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('mcgd', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function mcgd

!> Rolling Median (Statistic Functions): TA_MEDIAN
function median(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MEDIAN(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('median', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function median

!> Median Price (Price Transform): TA_MEDPRICE
function medprice(high, low) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(high)
   if (size(low) /= n) error stop 'medprice: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MEDPRICE(0, n - 1, high, low, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('medprice', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function medprice

!> Money Flow Index (Momentum Indicators): TA_MFI
function mfi(high, low, close, volume, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'mfi: inputs of different lengths'
   if (size(close) /= n) error stop 'mfi: inputs of different lengths'
   if (size(volume) /= n) error stop 'mfi: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MFI(0, n - 1, high, low, close, volume, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('mfi', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function mfi

!> MidPoint over period (Overlap Studies): TA_MIDPOINT
function midpoint(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MIDPOINT(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('midpoint', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function midpoint

!> Midpoint Price over period (Overlap Studies): TA_MIDPRICE
function midprice(high, low, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'midprice: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MIDPRICE(0, n - 1, high, low, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('midprice', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function midprice

!> Lowest value over a specified period (Math Operators): TA_MIN
function min_ta(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MIN(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('min_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function min_ta

!> Index of lowest value over a specified period (Math Operators): TA_MININDEX
function minindex(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   integer :: out(size(real))
   integer, intent(in), optional :: timeperiod
   integer, allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = 0
   if (n == 0) return
   ret = TA_MININDEX(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('minindex', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function minindex

!> Lowest and highest values over a specified period (Math Operators): TA_MINMAX
subroutine minmax(real, min_out, max_out, timeperiod)
   real(dp), intent(in) :: real(:)
   real(dp), allocatable, intent(out) :: min_out(:)
   real(dp), allocatable, intent(out) :: max_out(:)
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (min_out(n))
   min_out = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (max_out(n))
   max_out = nan_value()
   if (n == 0) return
   ret = TA_MINMAX(0, n - 1, real, p_timeperiod, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('minmax', ret)
   if (nb > 0) min_out(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) max_out(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine minmax

!> Indexes of lowest and highest values over a specified period (Math Operators): TA_MINMAXINDEX
subroutine minmaxindex(real, minidx, maxidx, timeperiod)
   real(dp), intent(in) :: real(:)
   integer, allocatable, intent(out) :: minidx(:)
   integer, allocatable, intent(out) :: maxidx(:)
   integer, intent(in), optional :: timeperiod
   integer, allocatable :: t0(:)
   integer, allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (minidx(n))
   minidx = 0
   allocate (t1(0:max(n, 1) - 1))
   allocate (maxidx(n))
   maxidx = 0
   if (n == 0) return
   ret = TA_MINMAXINDEX(0, n - 1, real, p_timeperiod, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('minmaxindex', ret)
   if (nb > 0) minidx(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) maxidx(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine minmaxindex

!> Minus Directional Indicator (Momentum Indicators): TA_MINUS_DI
function minus_di(high, low, close, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'minus_di: inputs of different lengths'
   if (size(close) /= n) error stop 'minus_di: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MINUS_DI(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('minus_di', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function minus_di

!> Minus Directional Movement (Momentum Indicators): TA_MINUS_DM
function minus_dm(high, low, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'minus_dm: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MINUS_DM(0, n - 1, high, low, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('minus_dm', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function minus_dm

!> Momentum (Momentum Indicators): TA_MOM
function mom(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MOM(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('mom', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function mom

!> Vector Arithmetic Mult (Math Operators): TA_MULT
function mult(real0, real1) result(out)
   real(dp), intent(in) :: real0(:)
   real(dp), intent(in) :: real1(:)
   real(dp) :: out(size(real0))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real0)
   if (size(real1) /= n) error stop 'mult: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_MULT(0, n - 1, real0, real1, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('mult', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function mult

!> Normalized Average True Range (Volatility Indicators): TA_NATR
function natr(high, low, close, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'natr: inputs of different lengths'
   if (size(close) /= n) error stop 'natr: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_NATR(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('natr', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function natr

!> Negative Volume Index (Volume Indicators): TA_NVI
function nvi(close, volume) result(out)
   real(dp), intent(in) :: close(:)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(close))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(close)
   if (size(volume) /= n) error stop 'nvi: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_NVI(0, n - 1, close, volume, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('nvi', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function nvi

!> On Balance Volume (Volume Indicators): TA_OBV
function obv(real, volume) result(out)
   real(dp), intent(in) :: real(:)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   if (size(volume) /= n) error stop 'obv: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_OBV(0, n - 1, real, volume, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('obv', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function obv

!> Bollinger Bands %B (Volatility Indicators): TA_PERCENTB
function percentb(real, timeperiod, nbdevup, nbdevdn, matype) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: nbdevup
   real(dp), intent(in), optional :: nbdevdn
   integer, intent(in), optional :: matype
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_nbdevup
   real(dp) :: p_nbdevdn
   integer :: p_matype
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_nbdevup = TA_REAL_DEFAULT
   if (present(nbdevup)) p_nbdevup = nbdevup
   p_nbdevdn = TA_REAL_DEFAULT
   if (present(nbdevdn)) p_nbdevdn = nbdevdn
   p_matype = TA_INTEGER_DEFAULT
   if (present(matype)) p_matype = matype
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_PERCENTB(0, n - 1, real, p_timeperiod, p_nbdevup, p_nbdevdn, p_matype, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('percentb', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function percentb

!> Percentile (nearest rank) (Statistic Functions): TA_PERCENTILE
function percentile(real, timeperiod, percentile_value) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: percentile_value
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_percentile_value
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_percentile_value = TA_REAL_DEFAULT
   if (present(percentile_value)) p_percentile_value = percentile_value
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_PERCENTILE(0, n - 1, real, p_timeperiod, p_percentile_value, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('percentile', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function percentile

!> Percent Rank (Statistic Functions): TA_PERCENTRANK
function percentrank(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_PERCENTRANK(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('percentrank', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function percentrank

!> Plus Directional Indicator (Momentum Indicators): TA_PLUS_DI
function plus_di(high, low, close, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'plus_di: inputs of different lengths'
   if (size(close) /= n) error stop 'plus_di: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_PLUS_DI(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('plus_di', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function plus_di

!> Plus Directional Movement (Momentum Indicators): TA_PLUS_DM
function plus_dm(high, low, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'plus_dm: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_PLUS_DM(0, n - 1, high, low, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('plus_dm', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function plus_dm

!> Percentage Price Oscillator (Momentum Indicators): TA_PPO
function ppo(real, fastperiod, slowperiod, matype) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: fastperiod
   integer, intent(in), optional :: slowperiod
   integer, intent(in), optional :: matype
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_fastperiod
   integer :: p_slowperiod
   integer :: p_matype
   n = size(real)
   p_fastperiod = TA_INTEGER_DEFAULT
   if (present(fastperiod)) p_fastperiod = fastperiod
   p_slowperiod = TA_INTEGER_DEFAULT
   if (present(slowperiod)) p_slowperiod = slowperiod
   p_matype = TA_INTEGER_DEFAULT
   if (present(matype)) p_matype = matype
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_PPO(0, n - 1, real, p_fastperiod, p_slowperiod, p_matype, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ppo', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ppo

!> Premier Stochastic Oscillator (Momentum Indicators): TA_PSO
function pso(high, low, close, fastk_period, emaperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: fastk_period
   integer, intent(in), optional :: emaperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_fastk_period
   integer :: p_emaperiod
   n = size(high)
   if (size(low) /= n) error stop 'pso: inputs of different lengths'
   if (size(close) /= n) error stop 'pso: inputs of different lengths'
   p_fastk_period = TA_INTEGER_DEFAULT
   if (present(fastk_period)) p_fastk_period = fastk_period
   p_emaperiod = TA_INTEGER_DEFAULT
   if (present(emaperiod)) p_emaperiod = emaperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_PSO(0, n - 1, high, low, close, p_fastk_period, p_emaperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('pso', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function pso

!> Psychological Line (Momentum Indicators): TA_PSY
function psy(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_PSY(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('psy', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function psy

!> Positive Volume Index (Volume Indicators): TA_PVI
function pvi(close, volume) result(out)
   real(dp), intent(in) :: close(:)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(close))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(close)
   if (size(volume) /= n) error stop 'pvi: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_PVI(0, n - 1, close, volume, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('pvi', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function pvi

!> Percentage Volume Oscillator (Volume Indicators): TA_PVO
function pvo(volume, fastperiod, slowperiod, matype) result(out)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(volume))
   integer, intent(in), optional :: fastperiod
   integer, intent(in), optional :: slowperiod
   integer, intent(in), optional :: matype
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_fastperiod
   integer :: p_slowperiod
   integer :: p_matype
   n = size(volume)
   p_fastperiod = TA_INTEGER_DEFAULT
   if (present(fastperiod)) p_fastperiod = fastperiod
   p_slowperiod = TA_INTEGER_DEFAULT
   if (present(slowperiod)) p_slowperiod = slowperiod
   p_matype = TA_INTEGER_DEFAULT
   if (present(matype)) p_matype = matype
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_PVO(0, n - 1, volume, p_fastperiod, p_slowperiod, p_matype, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('pvo', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function pvo

!> Price Volume Trend (Volume Indicators): TA_PVT
function pvt(close, volume) result(out)
   real(dp), intent(in) :: close(:)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(close))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(close)
   if (size(volume) /= n) error stop 'pvt: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_PVT(0, n - 1, close, volume, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('pvt', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function pvt

!> Qstick (Momentum Indicators): TA_QSTICK
function qstick(open, close, timeperiod) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(open))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(open)
   if (size(close) /= n) error stop 'qstick: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_QSTICK(0, n - 1, open, close, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('qstick', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function qstick

!> Wilder's Smoothed Moving Average (Overlap Studies): TA_RMA
function rma(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_RMA(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('rma', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function rma

!> Rate of change : ((price/prevPrice)-1)*100 (Momentum Indicators): TA_ROC
function roc(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ROC(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('roc', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function roc

!> Rate of change Percentage: (price-prevPrice)/prevPrice (Momentum Indicators): TA_ROCP
function rocp(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ROCP(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('rocp', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function rocp

!> Rate of change ratio: (price/prevPrice) (Momentum Indicators): TA_ROCR
function rocr(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ROCR(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('rocr', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function rocr

!> Rate of change ratio 100 scale: (price/prevPrice)*100 (Momentum Indicators): TA_ROCR100
function rocr100(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ROCR100(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('rocr100', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function rocr100

!> Rogers-Satchell Volatility (Volatility Indicators): TA_ROGERSSATCHELL
function rogerssatchell(open, high, low, close, timeperiod, annualization) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(open))
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: annualization
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_annualization
   n = size(open)
   if (size(high) /= n) error stop 'rogerssatchell: inputs of different lengths'
   if (size(low) /= n) error stop 'rogerssatchell: inputs of different lengths'
   if (size(close) /= n) error stop 'rogerssatchell: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_annualization = TA_REAL_DEFAULT
   if (present(annualization)) p_annualization = annualization
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ROGERSSATCHELL(0, n - 1, open, high, low, close, p_timeperiod, p_annualization, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('rogerssatchell', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function rogerssatchell

!> Relative Strength Index (Momentum Indicators): TA_RSI
function rsi(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_RSI(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('rsi', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function rsi

!> Relative Volatility Index (Volatility Indicators): TA_RVI
function rvi(real, timeperiod, stddevperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   integer, intent(in), optional :: stddevperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   integer :: p_stddevperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_stddevperiod = TA_INTEGER_DEFAULT
   if (present(stddevperiod)) p_stddevperiod = stddevperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_RVI(0, n - 1, real, p_timeperiod, p_stddevperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('rvi', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function rvi

!> Relative Volatility Index, refined high/low form (Volatility Indicators): TA_RVIR
function rvir(high, low, timeperiod, stddevperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   integer, intent(in), optional :: stddevperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   integer :: p_stddevperiod
   n = size(high)
   if (size(low) /= n) error stop 'rvir: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_stddevperiod = TA_INTEGER_DEFAULT
   if (present(stddevperiod)) p_stddevperiod = stddevperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_RVIR(0, n - 1, high, low, p_timeperiod, p_stddevperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('rvir', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function rvir

!> Relative Volume (Volume Indicators): TA_RVOL
function rvol(volume, timeperiod) result(out)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(volume))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(volume)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_RVOL(0, n - 1, volume, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('rvol', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function rvol

!> Parabolic SAR (Overlap Studies): TA_SAR
function sar(high, low, acceleration, maximum) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   real(dp), intent(in), optional :: acceleration
   real(dp), intent(in), optional :: maximum
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   real(dp) :: p_acceleration
   real(dp) :: p_maximum
   n = size(high)
   if (size(low) /= n) error stop 'sar: inputs of different lengths'
   p_acceleration = TA_REAL_DEFAULT
   if (present(acceleration)) p_acceleration = acceleration
   p_maximum = TA_REAL_DEFAULT
   if (present(maximum)) p_maximum = maximum
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SAR(0, n - 1, high, low, p_acceleration, p_maximum, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('sar', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function sar

!> Parabolic SAR - Extended (Overlap Studies): TA_SAREXT
function sarext(high, low, startvalue, offsetonreverse, accelerationinitlong, accelerationlong, &
   accelerationmaxlong, accelerationinitshort, accelerationshort, accelerationmaxshort) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp) :: out(size(high))
   real(dp), intent(in), optional :: startvalue
   real(dp), intent(in), optional :: offsetonreverse
   real(dp), intent(in), optional :: accelerationinitlong
   real(dp), intent(in), optional :: accelerationlong
   real(dp), intent(in), optional :: accelerationmaxlong
   real(dp), intent(in), optional :: accelerationinitshort
   real(dp), intent(in), optional :: accelerationshort
   real(dp), intent(in), optional :: accelerationmaxshort
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   real(dp) :: p_startvalue
   real(dp) :: p_offsetonreverse
   real(dp) :: p_accelerationinitlong
   real(dp) :: p_accelerationlong
   real(dp) :: p_accelerationmaxlong
   real(dp) :: p_accelerationinitshort
   real(dp) :: p_accelerationshort
   real(dp) :: p_accelerationmaxshort
   n = size(high)
   if (size(low) /= n) error stop 'sarext: inputs of different lengths'
   p_startvalue = TA_REAL_DEFAULT
   if (present(startvalue)) p_startvalue = startvalue
   p_offsetonreverse = TA_REAL_DEFAULT
   if (present(offsetonreverse)) p_offsetonreverse = offsetonreverse
   p_accelerationinitlong = TA_REAL_DEFAULT
   if (present(accelerationinitlong)) p_accelerationinitlong = accelerationinitlong
   p_accelerationlong = TA_REAL_DEFAULT
   if (present(accelerationlong)) p_accelerationlong = accelerationlong
   p_accelerationmaxlong = TA_REAL_DEFAULT
   if (present(accelerationmaxlong)) p_accelerationmaxlong = accelerationmaxlong
   p_accelerationinitshort = TA_REAL_DEFAULT
   if (present(accelerationinitshort)) p_accelerationinitshort = accelerationinitshort
   p_accelerationshort = TA_REAL_DEFAULT
   if (present(accelerationshort)) p_accelerationshort = accelerationshort
   p_accelerationmaxshort = TA_REAL_DEFAULT
   if (present(accelerationmaxshort)) p_accelerationmaxshort = accelerationmaxshort
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SAREXT(0, n - 1, high, low, p_startvalue, p_offsetonreverse, p_accelerationinitlong, &
   p_accelerationlong, p_accelerationmaxlong, p_accelerationinitshort, p_accelerationshort, &
   p_accelerationmaxshort, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('sarext', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function sarext

!> Rolling Sharpe Ratio (Statistic Functions): TA_SHARPE
function sharpe(real, timeperiod, riskfreerate, annualization) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: riskfreerate
   real(dp), intent(in), optional :: annualization
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_riskfreerate
   real(dp) :: p_annualization
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_riskfreerate = TA_REAL_DEFAULT
   if (present(riskfreerate)) p_riskfreerate = riskfreerate
   p_annualization = TA_REAL_DEFAULT
   if (present(annualization)) p_annualization = annualization
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SHARPE(0, n - 1, real, p_timeperiod, p_riskfreerate, p_annualization, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('sharpe', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function sharpe

!> Wilder Swing Index (Momentum Indicators): TA_SI
function si(open, high, low, close, limitmove) result(out)
   real(dp), intent(in) :: open(:)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(open))
   real(dp), intent(in), optional :: limitmove
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   real(dp) :: p_limitmove
   n = size(open)
   if (size(high) /= n) error stop 'si: inputs of different lengths'
   if (size(low) /= n) error stop 'si: inputs of different lengths'
   if (size(close) /= n) error stop 'si: inputs of different lengths'
   p_limitmove = TA_REAL_DEFAULT
   if (present(limitmove)) p_limitmove = limitmove
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SI(0, n - 1, open, high, low, close, p_limitmove, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('si', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function si

!> Vector Trigonometric Sin (Math Transform): TA_SIN
function sin_ta(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SIN(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('sin_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function sin_ta

!> Vector Trigonometric Sinh (Math Transform): TA_SINH
function sinh_ta(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SINH(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('sinh_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function sinh_ta

!> Rolling Skewness (Statistic Functions): TA_SKEW
function skew(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SKEW(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('skew', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function skew

!> Simple Moving Average (Overlap Studies): TA_SMA
function sma(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SMA(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('sma', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function sma

!> Stochastic Momentum Index (Momentum Indicators): TA_SMI
subroutine smi(high, low, close, smi_out, smisignal, timeperiod, fastperiod, slowperiod, signalperiod)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: smi_out(:)
   real(dp), allocatable, intent(out) :: smisignal(:)
   integer, intent(in), optional :: timeperiod
   integer, intent(in), optional :: fastperiod
   integer, intent(in), optional :: slowperiod
   integer, intent(in), optional :: signalperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   integer :: p_fastperiod
   integer :: p_slowperiod
   integer :: p_signalperiod
   n = size(high)
   if (size(low) /= n) error stop 'smi: inputs of different lengths'
   if (size(close) /= n) error stop 'smi: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_fastperiod = TA_INTEGER_DEFAULT
   if (present(fastperiod)) p_fastperiod = fastperiod
   p_slowperiod = TA_INTEGER_DEFAULT
   if (present(slowperiod)) p_slowperiod = slowperiod
   p_signalperiod = TA_INTEGER_DEFAULT
   if (present(signalperiod)) p_signalperiod = signalperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (smi_out(n))
   smi_out = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (smisignal(n))
   smisignal = nan_value()
   if (n == 0) return
   ret = TA_SMI(0, n - 1, high, low, close, p_timeperiod, p_fastperiod, p_slowperiod, p_signalperiod, beg, &
   nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('smi', ret)
   if (nb > 0) smi_out(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) smisignal(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine smi

!> Rolling Sortino Ratio (Statistic Functions): TA_SORTINO
function sortino(real, timeperiod, mar, annualization) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: mar
   real(dp), intent(in), optional :: annualization
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_mar
   real(dp) :: p_annualization
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_mar = TA_REAL_DEFAULT
   if (present(mar)) p_mar = mar
   p_annualization = TA_REAL_DEFAULT
   if (present(annualization)) p_annualization = annualization
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SORTINO(0, n - 1, real, p_timeperiod, p_mar, p_annualization, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('sortino', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function sortino

!> Vector Square Root (Math Transform): TA_SQRT
function sqrt_ta(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SQRT(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('sqrt_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function sqrt_ta

!> Squeeze Momentum and Level (Momentum Indicators): TA_SQZMOM
subroutine sqzmom(high, low, close, momentum, squeeze, bbperiod, nbdev, kcperiod, factorwide, factornormal, &
   factornarrow)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: momentum(:)
   integer, allocatable, intent(out) :: squeeze(:)
   integer, intent(in), optional :: bbperiod
   real(dp), intent(in), optional :: nbdev
   integer, intent(in), optional :: kcperiod
   real(dp), intent(in), optional :: factorwide
   real(dp), intent(in), optional :: factornormal
   real(dp), intent(in), optional :: factornarrow
   real(dp), allocatable :: t0(:)
   integer, allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_bbperiod
   real(dp) :: p_nbdev
   integer :: p_kcperiod
   real(dp) :: p_factorwide
   real(dp) :: p_factornormal
   real(dp) :: p_factornarrow
   n = size(high)
   if (size(low) /= n) error stop 'sqzmom: inputs of different lengths'
   if (size(close) /= n) error stop 'sqzmom: inputs of different lengths'
   p_bbperiod = TA_INTEGER_DEFAULT
   if (present(bbperiod)) p_bbperiod = bbperiod
   p_nbdev = TA_REAL_DEFAULT
   if (present(nbdev)) p_nbdev = nbdev
   p_kcperiod = TA_INTEGER_DEFAULT
   if (present(kcperiod)) p_kcperiod = kcperiod
   p_factorwide = TA_REAL_DEFAULT
   if (present(factorwide)) p_factorwide = factorwide
   p_factornormal = TA_REAL_DEFAULT
   if (present(factornormal)) p_factornormal = factornormal
   p_factornarrow = TA_REAL_DEFAULT
   if (present(factornarrow)) p_factornarrow = factornarrow
   allocate (t0(0:max(n, 1) - 1))
   allocate (momentum(n))
   momentum = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (squeeze(n))
   squeeze = 0
   if (n == 0) return
   ret = TA_SQZMOM(0, n - 1, high, low, close, p_bbperiod, p_nbdev, p_kcperiod, p_factorwide, p_factornormal, &
   p_factornarrow, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('sqzmom', ret)
   if (nb > 0) momentum(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) squeeze(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine sqzmom

!> Ehlers SuperSmoother Filter (Overlap Studies): TA_SSF
function ssf(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SSF(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ssf', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ssf

!> Schaff Trend Cycle (Momentum Indicators): TA_STC
function stc(real, fastperiod, slowperiod, cycleperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: fastperiod
   integer, intent(in), optional :: slowperiod
   integer, intent(in), optional :: cycleperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_fastperiod
   integer :: p_slowperiod
   integer :: p_cycleperiod
   n = size(real)
   p_fastperiod = TA_INTEGER_DEFAULT
   if (present(fastperiod)) p_fastperiod = fastperiod
   p_slowperiod = TA_INTEGER_DEFAULT
   if (present(slowperiod)) p_slowperiod = slowperiod
   p_cycleperiod = TA_INTEGER_DEFAULT
   if (present(cycleperiod)) p_cycleperiod = cycleperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_STC(0, n - 1, real, p_fastperiod, p_slowperiod, p_cycleperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('stc', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function stc

!> Standard Deviation (Statistic Functions): TA_STDDEV
function stddev(real, timeperiod, nbdev) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: nbdev
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_nbdev
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_nbdev = TA_REAL_DEFAULT
   if (present(nbdev)) p_nbdev = nbdev
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_STDDEV(0, n - 1, real, p_timeperiod, p_nbdev, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('stddev', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function stddev

!> Stochastic (Momentum Indicators): TA_STOCH
subroutine stoch(high, low, close, slowk, slowd, fastk_period, slowk_period, slowk_matype, slowd_period, &
   slowd_matype)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: slowk(:)
   real(dp), allocatable, intent(out) :: slowd(:)
   integer, intent(in), optional :: fastk_period
   integer, intent(in), optional :: slowk_period
   integer, intent(in), optional :: slowk_matype
   integer, intent(in), optional :: slowd_period
   integer, intent(in), optional :: slowd_matype
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_fastk_period
   integer :: p_slowk_period
   integer :: p_slowk_matype
   integer :: p_slowd_period
   integer :: p_slowd_matype
   n = size(high)
   if (size(low) /= n) error stop 'stoch: inputs of different lengths'
   if (size(close) /= n) error stop 'stoch: inputs of different lengths'
   p_fastk_period = TA_INTEGER_DEFAULT
   if (present(fastk_period)) p_fastk_period = fastk_period
   p_slowk_period = TA_INTEGER_DEFAULT
   if (present(slowk_period)) p_slowk_period = slowk_period
   p_slowk_matype = TA_INTEGER_DEFAULT
   if (present(slowk_matype)) p_slowk_matype = slowk_matype
   p_slowd_period = TA_INTEGER_DEFAULT
   if (present(slowd_period)) p_slowd_period = slowd_period
   p_slowd_matype = TA_INTEGER_DEFAULT
   if (present(slowd_matype)) p_slowd_matype = slowd_matype
   allocate (t0(0:max(n, 1) - 1))
   allocate (slowk(n))
   slowk = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (slowd(n))
   slowd = nan_value()
   if (n == 0) return
   ret = TA_STOCH(0, n - 1, high, low, close, p_fastk_period, p_slowk_period, p_slowk_matype, p_slowd_period, &
   p_slowd_matype, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('stoch', ret)
   if (nb > 0) slowk(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) slowd(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine stoch

!> Stochastic Fast (Momentum Indicators): TA_STOCHF
subroutine stochf(high, low, close, fastk, fastd, fastk_period, fastd_period, fastd_matype)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: fastk(:)
   real(dp), allocatable, intent(out) :: fastd(:)
   integer, intent(in), optional :: fastk_period
   integer, intent(in), optional :: fastd_period
   integer, intent(in), optional :: fastd_matype
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_fastk_period
   integer :: p_fastd_period
   integer :: p_fastd_matype
   n = size(high)
   if (size(low) /= n) error stop 'stochf: inputs of different lengths'
   if (size(close) /= n) error stop 'stochf: inputs of different lengths'
   p_fastk_period = TA_INTEGER_DEFAULT
   if (present(fastk_period)) p_fastk_period = fastk_period
   p_fastd_period = TA_INTEGER_DEFAULT
   if (present(fastd_period)) p_fastd_period = fastd_period
   p_fastd_matype = TA_INTEGER_DEFAULT
   if (present(fastd_matype)) p_fastd_matype = fastd_matype
   allocate (t0(0:max(n, 1) - 1))
   allocate (fastk(n))
   fastk = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (fastd(n))
   fastd = nan_value()
   if (n == 0) return
   ret = TA_STOCHF(0, n - 1, high, low, close, p_fastk_period, p_fastd_period, p_fastd_matype, beg, nb, t0, &
   t1)
   if (ret /= TA_SUCCESS) call ta_fail('stochf', ret)
   if (nb > 0) fastk(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) fastd(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine stochf

!> Stochastic Relative Strength Index (Momentum Indicators): TA_STOCHRSI
subroutine stochrsi(real, fastk, fastd, timeperiod, fastk_period, fastd_period, fastd_matype)
   real(dp), intent(in) :: real(:)
   real(dp), allocatable, intent(out) :: fastk(:)
   real(dp), allocatable, intent(out) :: fastd(:)
   integer, intent(in), optional :: timeperiod
   integer, intent(in), optional :: fastk_period
   integer, intent(in), optional :: fastd_period
   integer, intent(in), optional :: fastd_matype
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   integer :: p_fastk_period
   integer :: p_fastd_period
   integer :: p_fastd_matype
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_fastk_period = TA_INTEGER_DEFAULT
   if (present(fastk_period)) p_fastk_period = fastk_period
   p_fastd_period = TA_INTEGER_DEFAULT
   if (present(fastd_period)) p_fastd_period = fastd_period
   p_fastd_matype = TA_INTEGER_DEFAULT
   if (present(fastd_matype)) p_fastd_matype = fastd_matype
   allocate (t0(0:max(n, 1) - 1))
   allocate (fastk(n))
   fastk = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (fastd(n))
   fastd = nan_value()
   if (n == 0) return
   ret = TA_STOCHRSI(0, n - 1, real, p_timeperiod, p_fastk_period, p_fastd_period, p_fastd_matype, beg, nb, &
   t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('stochrsi', ret)
   if (nb > 0) fastk(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) fastd(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine stochrsi

!> Vector Arithmetic Subtraction (Math Operators): TA_SUB
function sub(real0, real1) result(out)
   real(dp), intent(in) :: real0(:)
   real(dp), intent(in) :: real1(:)
   real(dp) :: out(size(real0))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real0)
   if (size(real1) /= n) error stop 'sub: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SUB(0, n - 1, real0, real1, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('sub', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function sub

!> Summation (Math Operators): TA_SUM
function sum_ta(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SUM(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('sum_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function sum_ta

!> SuperTrend (Overlap Studies): TA_SUPERTREND
subroutine supertrend(high, low, close, supertrend_out, trend, timeperiod, multiplier)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: supertrend_out(:)
   integer, allocatable, intent(out) :: trend(:)
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: multiplier
   real(dp), allocatable :: t0(:)
   integer, allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_multiplier
   n = size(high)
   if (size(low) /= n) error stop 'supertrend: inputs of different lengths'
   if (size(close) /= n) error stop 'supertrend: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_multiplier = TA_REAL_DEFAULT
   if (present(multiplier)) p_multiplier = multiplier
   allocate (t0(0:max(n, 1) - 1))
   allocate (supertrend_out(n))
   supertrend_out = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (trend(n))
   trend = 0
   if (n == 0) return
   ret = TA_SUPERTREND(0, n - 1, high, low, close, p_timeperiod, p_multiplier, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('supertrend', ret)
   if (nb > 0) supertrend_out(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) trend(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine supertrend

!> Swiss Army Knife - Two-Pole High-Pass Filter (Cycle Indicators): TA_SWAK_2PHP
function swak_2php(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SWAK_2PHP(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('swak_2php', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function swak_2php

!> Swiss Army Knife - Band-Pass Filter (Cycle Indicators): TA_SWAK_BP
function swak_bp(real, timeperiod, delta) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: delta
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_delta
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_delta = TA_REAL_DEFAULT
   if (present(delta)) p_delta = delta
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SWAK_BP(0, n - 1, real, p_timeperiod, p_delta, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('swak_bp', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function swak_bp

!> Swiss Army Knife - Butterworth Filter (Overlap Studies): TA_SWAK_BUTTER
function swak_butter(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SWAK_BUTTER(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('swak_butter', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function swak_butter

!> Swiss Army Knife - Gaussian Filter (Overlap Studies): TA_SWAK_GAUSS
function swak_gauss(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SWAK_GAUSS(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('swak_gauss', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function swak_gauss

!> Swiss Army Knife - High-Pass Filter (Cycle Indicators): TA_SWAK_HP
function swak_hp(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_SWAK_HP(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('swak_hp', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function swak_hp

!> Triple Exponential Moving Average (T3) (Overlap Studies): TA_T3
function t3(real, timeperiod, vfactor) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: vfactor
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_vfactor
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_vfactor = TA_REAL_DEFAULT
   if (present(vfactor)) p_vfactor = vfactor
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_T3(0, n - 1, real, p_timeperiod, p_vfactor, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('t3', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function t3

!> Vector Trigonometric Tan (Math Transform): TA_TAN
function tan_ta(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_TAN(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('tan_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function tan_ta

!> Vector Trigonometric Tanh (Math Transform): TA_TANH
function tanh_ta(real) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(real)
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_TANH(0, n - 1, real, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('tanh_ta', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function tanh_ta

!> Triple Exponential Moving Average (Overlap Studies): TA_TEMA
function tema(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_TEMA(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('tema', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function tema

!> True Range (Volatility Indicators): TA_TRANGE
function trange(high, low, close) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(high)
   if (size(low) /= n) error stop 'trange: inputs of different lengths'
   if (size(close) /= n) error stop 'trange: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_TRANGE(0, n - 1, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('trange', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function trange

!> Triangular Moving Average (Overlap Studies): TA_TRIMA
function trima(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_TRIMA(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('trima', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function trima

!> 1-day Rate-Of-Change (ROC) of a Triple Smooth EMA (Momentum Indicators): TA_TRIX
function trix(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_TRIX(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('trix', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function trix

!> Time Series Forecast (Statistic Functions): TA_TSF
function tsf(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_TSF(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('tsf', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function tsf

!> True Strength Index (Momentum Indicators): TA_TSI
function tsi(real, firstperiod, secondperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: firstperiod
   integer, intent(in), optional :: secondperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_firstperiod
   integer :: p_secondperiod
   n = size(real)
   p_firstperiod = TA_INTEGER_DEFAULT
   if (present(firstperiod)) p_firstperiod = firstperiod
   p_secondperiod = TA_INTEGER_DEFAULT
   if (present(secondperiod)) p_secondperiod = secondperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_TSI(0, n - 1, real, p_firstperiod, p_secondperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('tsi', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function tsi

!> Typical Price (Price Transform): TA_TYPPRICE
function typprice(high, low, close) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(high)
   if (size(low) /= n) error stop 'typprice: inputs of different lengths'
   if (size(close) /= n) error stop 'typprice: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_TYPPRICE(0, n - 1, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('typprice', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function typprice

!> Ulcer Index (Volatility Indicators): TA_ULCER
function ulcer(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ULCER(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ulcer', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ulcer

!> Ulcer Index, rolling high (Volatility Indicators): TA_ULCER_ROLL
function ulcer_roll(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ULCER_ROLL(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ulcer_roll', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ulcer_roll

!> Ultimate Oscillator (Momentum Indicators): TA_ULTOSC
function ultosc(high, low, close, timeperiod1, timeperiod2, timeperiod3) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod1
   integer, intent(in), optional :: timeperiod2
   integer, intent(in), optional :: timeperiod3
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod1
   integer :: p_timeperiod2
   integer :: p_timeperiod3
   n = size(high)
   if (size(low) /= n) error stop 'ultosc: inputs of different lengths'
   if (size(close) /= n) error stop 'ultosc: inputs of different lengths'
   p_timeperiod1 = TA_INTEGER_DEFAULT
   if (present(timeperiod1)) p_timeperiod1 = timeperiod1
   p_timeperiod2 = TA_INTEGER_DEFAULT
   if (present(timeperiod2)) p_timeperiod2 = timeperiod2
   p_timeperiod3 = TA_INTEGER_DEFAULT
   if (present(timeperiod3)) p_timeperiod3 = timeperiod3
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ULTOSC(0, n - 1, high, low, close, p_timeperiod1, p_timeperiod2, p_timeperiod3, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('ultosc', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function ultosc

!> Variance (Statistic Functions): TA_VAR
function var(real, timeperiod, nbdev) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), intent(in), optional :: nbdev
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   real(dp) :: p_nbdev
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_nbdev = TA_REAL_DEFAULT
   if (present(nbdev)) p_nbdev = nbdev
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_VAR(0, n - 1, real, p_timeperiod, p_nbdev, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('var', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function var

!> Vertical Horizontal Filter (Momentum Indicators): TA_VHF
function vhf(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_VHF(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('vhf', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function vhf

!> Variable Index Dynamic Average (Overlap Studies): TA_VIDYA
function vidya(real, timeperiod, cmoperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   integer, intent(in), optional :: cmoperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   integer :: p_cmoperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   p_cmoperiod = TA_INTEGER_DEFAULT
   if (present(cmoperiod)) p_cmoperiod = cmoperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_VIDYA(0, n - 1, real, p_timeperiod, p_cmoperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('vidya', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function vidya

!> Vortex Indicator (Momentum Indicators): TA_VORTEX
subroutine vortex(high, low, close, plusvi, minusvi, timeperiod)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: plusvi(:)
   real(dp), allocatable, intent(out) :: minusvi(:)
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'vortex: inputs of different lengths'
   if (size(close) /= n) error stop 'vortex: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (plusvi(n))
   plusvi = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (minusvi(n))
   minusvi = nan_value()
   if (n == 0) return
   ret = TA_VORTEX(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('vortex', ret)
   if (nb > 0) plusvi(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) minusvi(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine vortex

!> Volume Weighted Average Price (Volume Indicators): TA_VWAP
function vwap(high, low, close, volume) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(high))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(high)
   if (size(low) /= n) error stop 'vwap: inputs of different lengths'
   if (size(close) /= n) error stop 'vwap: inputs of different lengths'
   if (size(volume) /= n) error stop 'vwap: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_VWAP(0, n - 1, high, low, close, volume, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('vwap', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function vwap

!> Volume Weighted Moving Average (Overlap Studies): TA_VWMA
function vwma(real, volume, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp), intent(in) :: volume(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   if (size(volume) /= n) error stop 'vwma: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_VWMA(0, n - 1, real, volume, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('vwma', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function vwma

!> Williams' Accumulation/Distribution (Momentum Indicators): TA_WAD
function wad(high, low, close) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(high)
   if (size(low) /= n) error stop 'wad: inputs of different lengths'
   if (size(close) /= n) error stop 'wad: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_WAD(0, n - 1, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('wad', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function wad

!> WaveTrend Oscillator (Momentum Indicators): TA_WAVETREND
subroutine wavetrend(high, low, close, wt1, wt2, channelperiod, averageperiod, signalperiod)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp), allocatable, intent(out) :: wt1(:)
   real(dp), allocatable, intent(out) :: wt2(:)
   integer, intent(in), optional :: channelperiod
   integer, intent(in), optional :: averageperiod
   integer, intent(in), optional :: signalperiod
   real(dp), allocatable :: t0(:)
   real(dp), allocatable :: t1(:)
   integer :: n, beg, nb, ret
   integer :: p_channelperiod
   integer :: p_averageperiod
   integer :: p_signalperiod
   n = size(high)
   if (size(low) /= n) error stop 'wavetrend: inputs of different lengths'
   if (size(close) /= n) error stop 'wavetrend: inputs of different lengths'
   p_channelperiod = TA_INTEGER_DEFAULT
   if (present(channelperiod)) p_channelperiod = channelperiod
   p_averageperiod = TA_INTEGER_DEFAULT
   if (present(averageperiod)) p_averageperiod = averageperiod
   p_signalperiod = TA_INTEGER_DEFAULT
   if (present(signalperiod)) p_signalperiod = signalperiod
   allocate (t0(0:max(n, 1) - 1))
   allocate (wt1(n))
   wt1 = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (wt2(n))
   wt2 = nan_value()
   if (n == 0) return
   ret = TA_WAVETREND(0, n - 1, high, low, close, p_channelperiod, p_averageperiod, p_signalperiod, beg, nb, &
   t0, t1)
   if (ret /= TA_SUCCESS) call ta_fail('wavetrend', ret)
   if (nb > 0) wt1(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) wt2(beg + 1:beg + nb) = t1(0:nb - 1)
end subroutine wavetrend

!> Weighted Close Price (Price Transform): TA_WCLPRICE
function wclprice(high, low, close) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   n = size(high)
   if (size(low) /= n) error stop 'wclprice: inputs of different lengths'
   if (size(close) /= n) error stop 'wclprice: inputs of different lengths'
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_WCLPRICE(0, n - 1, high, low, close, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('wclprice', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function wclprice

!> Williams' %R (Momentum Indicators): TA_WILLR
function willr(high, low, close, timeperiod) result(out)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), intent(in) :: close(:)
   real(dp) :: out(size(high))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(high)
   if (size(low) /= n) error stop 'willr: inputs of different lengths'
   if (size(close) /= n) error stop 'willr: inputs of different lengths'
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_WILLR(0, n - 1, high, low, close, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('willr', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function willr

!> Weighted Moving Average (Overlap Studies): TA_WMA
function wma(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_WMA(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('wma', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function wma

!> Zig Zag (Overlap Studies): TA_ZIGZAG
subroutine zigzag(high, low, zigzag_out, trend, pivotidx, sensitivity, mintrendlength)
   real(dp), intent(in) :: high(:)
   real(dp), intent(in) :: low(:)
   real(dp), allocatable, intent(out) :: zigzag_out(:)
   integer, allocatable, intent(out) :: trend(:)
   integer, allocatable, intent(out) :: pivotidx(:)
   real(dp), intent(in), optional :: sensitivity
   integer, intent(in), optional :: mintrendlength
   real(dp), allocatable :: t0(:)
   integer, allocatable :: t1(:)
   integer, allocatable :: t2(:)
   integer :: n, beg, nb, ret
   real(dp) :: p_sensitivity
   integer :: p_mintrendlength
   n = size(high)
   if (size(low) /= n) error stop 'zigzag: inputs of different lengths'
   p_sensitivity = TA_REAL_DEFAULT
   if (present(sensitivity)) p_sensitivity = sensitivity
   p_mintrendlength = TA_INTEGER_DEFAULT
   if (present(mintrendlength)) p_mintrendlength = mintrendlength
   allocate (t0(0:max(n, 1) - 1))
   allocate (zigzag_out(n))
   zigzag_out = nan_value()
   allocate (t1(0:max(n, 1) - 1))
   allocate (trend(n))
   trend = 0
   allocate (t2(0:max(n, 1) - 1))
   allocate (pivotidx(n))
   pivotidx = 0
   if (n == 0) return
   ret = TA_ZIGZAG(0, n - 1, high, low, p_sensitivity, p_mintrendlength, beg, nb, t0, t1, t2)
   if (ret /= TA_SUCCESS) call ta_fail('zigzag', ret)
   if (nb > 0) zigzag_out(beg + 1:beg + nb) = t0(0:nb - 1)
   if (nb > 0) trend(beg + 1:beg + nb) = t1(0:nb - 1)
   if (nb > 0) pivotidx(beg + 1:beg + nb) = t2(0:nb - 1)
end subroutine zigzag

!> Zero-Lag Exponential Moving Average (Overlap Studies): TA_ZLEMA
function zlema(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ZLEMA(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('zlema', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function zlema

!> Z-Score (Statistic Functions): TA_ZSCORE
function zscore(real, timeperiod) result(out)
   real(dp), intent(in) :: real(:)
   real(dp) :: out(size(real))
   integer, intent(in), optional :: timeperiod
   real(dp), allocatable :: t0(:)
   integer :: n, beg, nb, ret
   integer :: p_timeperiod
   n = size(real)
   p_timeperiod = TA_INTEGER_DEFAULT
   if (present(timeperiod)) p_timeperiod = timeperiod
   allocate (t0(0:max(n, 1) - 1))
   out = nan_value()
   if (n == 0) return
   ret = TA_ZSCORE(0, n - 1, real, p_timeperiod, beg, nb, t0)
   if (ret /= TA_SUCCESS) call ta_fail('zscore', ret)
   if (nb > 0) out(beg + 1:beg + nb) = t0(0:nb - 1)
end function zscore

end module talib
