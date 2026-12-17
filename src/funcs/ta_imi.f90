!> Intraday Momentum Index (Momentum Indicators): TA-Lib's TA_IMI,
!> translated from its C source (src/ta_func/ta_IMI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_imi
use ta_common
use ta_defs
implicit none
private
public :: TA_IMI_Lookback, TA_IMI

contains

integer function TA_IMI_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_IMI_Lookback

integer function TA_IMI(startIdx, endIdx, inOpen, inClose, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inOpen(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: lookback
   integer :: outIdx
   real(dp) :: upsum
   real(dp) :: downsum
   integer :: i
   real(dp) :: diff
   real(dp) :: up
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
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outIdx = 0
   lookback = TA_IMI_Lookback(optInTimePeriod)
   if (startIdx < lookback) then
      startIdx = lookback
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outBegIdx = startIdx
   do while (startIdx <= endIdx)
      upsum = 0.0_dp
      downsum = 0.0_dp
      do i = (startIdx - (optInTimePeriod - 1)), startIdx
         diff = inClose(i) - inOpen(i)
         up = (diff + abs(diff)) * 0.5_dp
         upsum = upsum + up
         downsum = downsum + (up - diff)
      end do
      outReal(outIdx) = merge(50.0_dp, (100.0_dp * (upsum / (upsum + downsum))), ((upsum + downsum) == 0.0_dp))
      startIdx = startIdx + 1
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_IMI

end module ta_func_imi
