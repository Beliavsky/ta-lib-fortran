!> Swiss Army Knife - Two-Pole High-Pass Filter (Cycle Indicators): TA-Lib's TA_SWAK_2PHP,
!> translated from its C source (src/ta_func/ta_SWAK_2PHP.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_swak_2php
use ta_common
use ta_defs
implicit none
private
public :: TA_SWAK_2PHP_Lookback, TA_SWAK_2PHP

contains

integer function TA_SWAK_2PHP_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = -1
      return
   end if
   ta_ret = merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_SWAK_2PHP), merge(((((10 + 3) * (optInTimePeriod + 2)) + 8) / 9), ((((19  &
      + 3) * (optInTimePeriod + 2)) + 8) / 9), (TA_Globals%unstablePeriod(TA_FUNC_UNST_SWAK_2PHP) == (100000000 + 4))),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_SWAK_2PHP) <= 100000000))
   return
end function TA_SWAK_2PHP_Lookback

integer function TA_SWAK_2PHP(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: i
   integer :: outIdx
   integer :: today
   integer :: lookbackTotal
   real(dp) :: s
   real(dp) :: b2p
   real(dp) :: a2p
   real(dp) :: om
   real(dp) :: c0
   real(dp) :: a1
   real(dp) :: a2
   real(dp) :: x0
   real(dp) :: x1
   real(dp) :: x2
   real(dp) :: y
   real(dp) :: y1
   real(dp) :: y2
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_SWAK_2PHP_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   s = sin((3.141592653589793_dp / real(optInTimePeriod, dp)))
   b2p = 2.415_dp * ((2.0_dp * s) * s)
   a2p = (-b2p) + sqrt(ieee_fma(b2p, b2p, (2.0_dp * b2p)))
   om = 1.0_dp - a2p
   c0 = (1.0_dp - (a2p / 2.0_dp)) * (1.0_dp - (a2p / 2.0_dp))
   a1 = 2.0_dp * om
   a2 = -(om * om)
   today = startIdx - lookbackTotal
   x1 = inReal(today)
   x2 = x1
   y1 = 0.0_dp
   y2 = 0.0_dp
   i = lookbackTotal
   do while (i /= 0)
      x0 = inReal(today)
      y = ieee_fma(a1, y1, ieee_fma(a2, y2, (c0 * ((x0 - (2.0_dp * x1)) + x2))))
      x2 = x1
      x1 = x0
      y2 = y1
      y1 = y
      today = today + 1
      i = i - 1
   end do
   outIdx = 0
   do while (today <= endIdx)
      x0 = inReal(today)
      y = ieee_fma(a1, y1, ieee_fma(a2, y2, (c0 * ((x0 - (2.0_dp * x1)) + x2))))
      x2 = x1
      x1 = x0
      y2 = y1
      y1 = y
      outReal(outIdx) = y
      outIdx = outIdx + 1
      today = today + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_SWAK_2PHP

end module ta_func_swak_2php
