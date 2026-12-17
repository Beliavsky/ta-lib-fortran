!> The talib functions (full-length arrays, optional parameters) against the TA-Lib
!> interface they wrap
program test_talib
use ta_lib
use talib
use ta_test_utils, only: load_data, n_bars, open, high, low, close, volume
use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
implicit none
real(dp) :: o(0:n_bars - 1), o2(0:n_bars - 1), o3(0:n_bars - 1)
integer :: oi(0:n_bars - 1)
real(dp), allocatable :: y(:), m(:), s(:), h(:), up(:), mid(:), lo(:)
integer, allocatable :: c(:)
integer :: ret, beg, nb, nfail
nfail = 0
call load_data()

! a moving average: NaN before the first value, then TA_SMA's values
y = sma(close, timeperiod=20)
ret = TA_SMA(0, n_bars - 1, close, 20, beg, nb, o)
call check('sma', all(ieee_is_nan(y(1:beg))) .and. all(y(beg + 1:beg + nb) == o(0:nb - 1)) .and. &
   size(y) == n_bars)
! the default period (30)
y = sma(close)
ret = TA_SMA(0, n_bars - 1, close, 30, beg, nb, o)
call check('sma default', beg == 29 .and. all(y(beg + 1:) == o(0:nb - 1)))
! several outputs
call macd(close, m, s, h, fastperiod=8, slowperiod=21, signalperiod=5)
ret = TA_MACD(0, n_bars - 1, close, 8, 21, 5, beg, nb, o, o2, o3)
call check('macd', all(ieee_is_nan(m(1:beg))) .and. all(m(beg + 1:) == o(0:nb - 1)) .and. &
   all(s(beg + 1:) == o2(0:nb - 1)) .and. all(h(beg + 1:) == o3(0:nb - 1)))
call bbands(close, up, mid, lo, timeperiod=10, nbdevup=1.5_dp, matype=TA_MAType_EMA)
ret = TA_BBANDS(0, n_bars - 1, close, 10, 1.5_dp, TA_REAL_DEFAULT, TA_MAType_EMA, beg, nb, o, o2, o3)
call check('bbands', all(up(beg + 1:) == o(0:nb - 1)) .and. all(mid(beg + 1:) == o2(0:nb - 1)) .and. &
   all(lo(beg + 1:) == o3(0:nb - 1)))
! integer outputs: 0 before the first value
c = cdlengulfing(open, high, low, close)
ret = TA_CDLENGULFING(0, n_bars - 1, open, high, low, close, beg, nb, oi)
call check('cdlengulfing', all(c(1:beg) == 0) .and. all(c(beg + 1:) == oi(0:nb - 1)) .and. &
   any(c /= 0))
! an intrinsic's name
y = max_ta(high, timeperiod=5)
ret = TA_MAX(0, n_bars - 1, high, 5, beg, nb, o)
call check('max_ta', all(y(beg + 1:) == o(0:nb - 1)))
! volume and an empty input
y = obv(close, volume)
ret = TA_OBV(0, n_bars - 1, close, volume, beg, nb, o)
call check('obv', all(y(beg + 1:) == o(0:nb - 1)))
y = sma(close(0:-1))
call check('empty input', size(y) == 0)
! unstable period: the first values of EMA are dropped
ret = TA_SetUnstablePeriod(TA_FUNC_UNST_EMA, 10)
y = ema(close, timeperiod=10)
call check('unstable period', count(ieee_is_nan(y)) == 19)
ret = TA_SetUnstablePeriod(TA_FUNC_UNST_ALL, 0)
write (*, '(a,i0,a)') 'talib functions: ', nfail, ' failed'
if (nfail > 0) error stop 1

contains

subroutine check(name, ok)
character(len=*), intent(in) :: name
logical, intent(in) :: ok
if (ok) then
   write (*, '(a)') 'pass '//name
else
   write (*, '(a)') 'FAIL '//name
   nfail = nfail + 1
end if
end subroutine check

end program test_talib
