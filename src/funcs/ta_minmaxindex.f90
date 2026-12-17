!> Indexes of lowest and highest values over a specified period (Math Operators): TA-Lib's TA_MINMAXINDEX,
!> translated from its C source (src/ta_func/ta_MINMAXINDEX.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_minmaxindex
use ta_common
use ta_defs
implicit none
private
public :: TA_MINMAXINDEX_Lookback, TA_MINMAXINDEX

contains

integer function TA_MINMAXINDEX_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 30
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_MINMAXINDEX_Lookback

integer function TA_MINMAXINDEX(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outMinIdx, outMaxIdx)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   integer, intent(inout) :: outMinIdx(0:)
   integer, intent(inout) :: outMaxIdx(0:)
   real(dp) :: highest
   real(dp) :: lowest
   real(dp) :: tmpHigh
   real(dp) :: tmpLow
   integer :: outIdx
   integer :: nbInitialElementNeeded
   integer :: trailingIdx
   integer :: today
   integer :: i
   integer :: highestIdx
   integer :: lowestIdx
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
      optInTimePeriod = 30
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
      tmpHigh = inReal(today)
      tmpLow = tmpHigh
      if (highestIdx < trailingIdx) then
         highestIdx = today
         highest = tmpHigh
         i = today
         do while (i > trailingIdx)
            i = i - 1
            tmpHigh = inReal(i)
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
         lowestIdx = today
         lowest = tmpLow
         i = today
         do while (i > trailingIdx)
            i = i - 1
            tmpLow = inReal(i)
            if (tmpLow < lowest) then
               lowestIdx = i
               lowest = tmpLow
            end if
         end do
      else if (tmpLow <= lowest) then
         lowestIdx = today
         lowest = tmpLow
      end if
      outMaxIdx(outIdx) = highestIdx
      outMinIdx(outIdx) = lowestIdx
      outIdx = outIdx + 1
      trailingIdx = trailingIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MINMAXINDEX

end module ta_func_minmaxindex
