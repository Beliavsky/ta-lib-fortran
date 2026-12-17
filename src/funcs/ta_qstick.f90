!> Qstick (Momentum Indicators): TA-Lib's TA_QSTICK,
!> translated from its C source (src/ta_func/ta_QSTICK.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_qstick
use ta_common
use ta_defs
implicit none
private
public :: TA_QSTICK_Lookback, TA_QSTICK

contains

integer function TA_QSTICK_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_QSTICK_Lookback

integer function TA_QSTICK(startIdx, endIdx, inOpen, inClose, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inOpen(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: periodTotal
   real(dp) :: tempReal
   integer :: i
   integer :: outIdx
   integer :: trailingIdx
   integer :: lookbackTotal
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
      optInTimePeriod = 10
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = optInTimePeriod - 1
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   periodTotal = 0.0_dp
   trailingIdx = startIdx - lookbackTotal
   i = trailingIdx
   if (optInTimePeriod > 1) then
      do while (i < startIdx)
         periodTotal = periodTotal + (inClose(i) - inOpen(i))
         i = i + 1
      end do
   end if
   outIdx = 0
   do while (i <= endIdx)
      periodTotal = periodTotal + (inClose(i) - inOpen(i))
      i = i + 1
      tempReal = periodTotal
      periodTotal = periodTotal - (inClose(trailingIdx) - inOpen(trailingIdx))
      trailingIdx = trailingIdx + 1
      outReal(outIdx) = tempReal / real(optInTimePeriod, dp)
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_QSTICK

end module ta_func_qstick
