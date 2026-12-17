!> Technical indicators of daily prices with ta-lib-fortran: the talib functions (arrays
!> as long as the prices) and TA-Lib's own interface
program xtalib
use ta_lib
use talib
implicit none
integer, parameter :: n = 300
real(dp) :: open(n), high(n), low(n), close(n), volume(n), r1, r2
real(dp), allocatable :: sma20(:), rsi14(:), m(:), s(:), h(:), up(:), mid(:), lo(:), atr14(:)
integer, allocatable :: engulfing(:), hammer(:)
real(dp) :: out(0:n - 1)
integer :: u, i, ret, beg, nb
character(len=200) :: line
open (newunit=u, file='data/test_ohlcv.csv', status='old', action='read')
read (u, '(a)') line
do i = 1, n
   read (u, *) open(i), high(i), low(i), close(i), volume(i), r1, r2
end do
close (u)

! as Python's talib: optional parameters, NaN before the first value
sma20 = sma(close, timeperiod=20)
rsi14 = rsi(close, timeperiod=14)
atr14 = atr(high, low, close, timeperiod=14)
call macd(close, m, s, h)                       ! 12, 26 and 9 by default
call bbands(close, up, mid, lo, timeperiod=20, nbdevup=2.0_dp, nbdevdn=2.0_dp, matype=TA_MAType_SMA)
engulfing = cdlengulfing(open, high, low, close)
hammer = cdlhammer(open, high, low, close)
print '(a5,a9,4a9,3a9,2a6)', 'bar', 'close', 'sma20', 'rsi14', 'atr14', 'macd', 'bb_low', 'bb_up', &
   'hist', 'engf', 'hamr'
do i = n - 9, n
   print '(i5,f9.2,4f9.3,3f9.3,2i6)', i, close(i), sma20(i), rsi14(i), atr14(i), m(i), lo(i), up(i), &
      h(i), engulfing(i), hammer(i)
end do
print '(/,a,i0,a,i0)', 'engulfing patterns: ', count(engulfing /= 0), ', hammers: ', count(hammer /= 0)

! TA-Lib's interface: indices from 0, the range to compute, the first index and the
! number of values written
ret = TA_KAMA(0, n - 1, close, 10, beg, nb, out)
print '(/,a,i0,a,i0,a,i0,a,f0.4)', 'TA_KAMA: return code ', ret, ', first bar ', beg, ', values ', nb, &
   ', last ', out(nb - 1)
print '(a,i0)', 'TA_KAMA lookback: ', TA_KAMA_Lookback(10)
end program xtalib
