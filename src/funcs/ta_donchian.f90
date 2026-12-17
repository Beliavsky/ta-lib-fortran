!> Donchian Channels (Overlap Studies): TA-Lib's TA_DONCHIAN,
!> translated from its C source (src/ta_func/ta_DONCHIAN.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_donchian
use ta_common
use ta_defs
implicit none
private
public :: TA_DONCHIAN_Lookback, TA_DONCHIAN

contains

integer function TA_DONCHIAN_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_DONCHIAN_Lookback

integer function TA_DONCHIAN(startIdx, endIdx, inHigh, inLow, optInTimePeriod, outBegIdx, outNBElement, outRealUpperBand,  &
   outRealMiddleBand, outRealLowerBand) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outRealUpperBand(0:)
   real(dp), intent(inout) :: outRealMiddleBand(0:)
   real(dp), intent(inout) :: outRealLowerBand(0:)
   real(dp) :: lowest
   real(dp) :: highest
   real(dp) :: tmpLow
   real(dp) :: tmpHigh
   integer :: outIdx
   integer :: nbInitialElementNeeded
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
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   nbInitialElementNeeded = optInTimePeriod - 1
   if (startIdx < nbInitialElementNeeded) then
      startIdx = nbInitialElementNeeded
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   today = startIdx
   trailingIdx = startIdx - nbInitialElementNeeded
   highestIdx = -1
   highest = 0.0_dp
   lowestIdx = -1
   lowest = 0.0_dp
   do while (today <= endIdx)
      tmpHigh = inHigh(today)
      tmpLow = inLow(today)
      if (highestIdx < trailingIdx) then
         highestIdx = trailingIdx
         highest = inHigh(highestIdx)
         i = highestIdx
         do
            i = i + 1
            ta_cond = i <= today
            if (.not. ta_cond) exit
            tmpHigh = inHigh(i)
            if (tmpHigh > highest) then
               highestIdx = i
               highest = tmpHigh
            end if
         end do
      else if (tmpHigh >= highest) then
         highestIdx = today
         highest = tmpHigh
      end if
      if (lowestIdx < trailingIdx) then
         lowestIdx = trailingIdx
         lowest = inLow(lowestIdx)
         i = lowestIdx
         do
            i = i + 1
            ta_cond = i <= today
            if (.not. ta_cond) exit
            tmpLow = inLow(i)
            if (tmpLow < lowest) then
               lowestIdx = i
               lowest = tmpLow
            end if
         end do
      else if (tmpLow <= lowest) then
         lowestIdx = today
         lowest = tmpLow
      end if
      outRealUpperBand(outIdx) = highest
      outRealLowerBand(outIdx) = lowest
      outRealMiddleBand(outIdx) = (highest + lowest) / 2.0_dp
      outIdx = outIdx + 1
      trailingIdx = trailingIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_DONCHIAN

end module ta_func_donchian
