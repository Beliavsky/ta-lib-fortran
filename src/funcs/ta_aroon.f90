!> Aroon (Momentum Indicators): TA-Lib's TA_AROON,
!> translated from its C source (src/ta_func/ta_AROON.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_aroon
use ta_common
use ta_defs
implicit none
private
public :: TA_AROON_Lookback, TA_AROON

contains

integer function TA_AROON_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_AROON_Lookback

integer function TA_AROON(startIdx, endIdx, inHigh, inLow, optInTimePeriod, outBegIdx, outNBElement, outAroonDown, outAroonUp)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outAroonDown(0:)
   real(dp), intent(inout) :: outAroonUp(0:)
   real(dp) :: lowest
   real(dp) :: highest
   real(dp) :: tmp
   real(dp) :: factor
   integer :: outIdx
   integer :: trailingIdx
   integer :: lowestIdx
   integer :: highestIdx
   integer :: today
   integer :: i
   logical :: ta_cond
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
   if (startIdx < optInTimePeriod) then
      startIdx = optInTimePeriod
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   today = startIdx
   trailingIdx = startIdx - optInTimePeriod
   lowestIdx = -1
   highestIdx = -1
   lowest = 0.0_dp
   highest = 0.0_dp
   factor = 100.0_dp / real(optInTimePeriod, dp)
   do while (today <= endIdx)
      tmp = inLow(today)
      if (lowestIdx < trailingIdx) then
         lowestIdx = trailingIdx
         lowest = inLow(lowestIdx)
         i = lowestIdx
         do
            i = i + 1
            ta_cond = i <= today
            if (.not. ta_cond) exit
            tmp = inLow(i)
            if (tmp <= lowest) then
               lowestIdx = i
               lowest = tmp
            end if
         end do
      else if (tmp <= lowest) then
         lowestIdx = today
         lowest = tmp
      end if
      tmp = inHigh(today)
      if (highestIdx < trailingIdx) then
         highestIdx = trailingIdx
         highest = inHigh(highestIdx)
         i = highestIdx
         do
            i = i + 1
            ta_cond = i <= today
            if (.not. ta_cond) exit
            tmp = inHigh(i)
            if (tmp >= highest) then
               highestIdx = i
               highest = tmp
            end if
         end do
      else if (tmp >= highest) then
         highestIdx = today
         highest = tmp
      end if
      outAroonUp(outIdx) = factor * (optInTimePeriod - (today - highestIdx))
      outAroonDown(outIdx) = factor * (optInTimePeriod - (today - lowestIdx))
      outIdx = outIdx + 1
      trailingIdx = trailingIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_AROON

end module ta_func_aroon
