!> Swiss Army Knife - High-Pass Filter (Cycle Indicators): TA-Lib's TA_SWAK_HP,
!> translated from its C source (src/ta_func/ta_SWAK_HP.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_swak_hp
use ta_common
use ta_defs
implicit none
private
public :: TA_SWAK_HP_Lookback, TA_SWAK_HP

contains

integer function TA_SWAK_HP_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 5) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_SWAK_HP), merge((((10 * optInTimePeriod) + 5) / 6), (((19 *  &
      optInTimePeriod) + 5) / 6), (TA_Globals%unstablePeriod(TA_FUNC_UNST_SWAK_HP) == (100000000 + 4))),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_SWAK_HP) <= 100000000))
   return
end function TA_SWAK_HP_Lookback

integer function TA_SWAK_HP(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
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
   real(dp) :: h
   real(dp) :: sh
   real(dp) :: ch
   real(dp) :: a1p
   real(dp) :: c0
   real(dp) :: a1
   real(dp) :: x0
   real(dp) :: x1
   real(dp) :: y
   real(dp) :: y1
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
   else if ((optInTimePeriod < 5) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_SWAK_HP_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   h = 3.141592653589793_dp / real(optInTimePeriod, dp)
   sh = sin(h)
   ch = cos(h)
   a1p = ((2.0_dp * sh) * (ch - sh)) / (1.0_dp - ((2.0_dp * sh) * sh))
   c0 = 1.0_dp - (a1p / 2.0_dp)
   a1 = 1.0_dp - a1p
   today = startIdx - lookbackTotal
   x1 = inReal(today)
   y1 = 0.0_dp
   i = lookbackTotal
   do while (i /= 0)
      x0 = inReal(today)
      y = ieee_fma(a1, y1, (c0 * (x0 - x1)))
      x1 = x0
      y1 = y
      today = today + 1
      i = i - 1
   end do
   outIdx = 0
   do while (today <= endIdx)
      x0 = inReal(today)
      y = ieee_fma(a1, y1, (c0 * (x0 - x1)))
      x1 = x0
      y1 = y
      outReal(outIdx) = y
      outIdx = outIdx + 1
      today = today + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_SWAK_HP

end module ta_func_swak_hp
