!> Index of highest value over a specified period (Math Operators): TA-Lib's TA_MAXINDEX,
!> translated from its C source (src/ta_func/ta_MAXINDEX.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_maxindex
use ta_common
use ta_defs
implicit none
private
public :: TA_MAXINDEX_Lookback, TA_MAXINDEX

contains

integer function TA_MAXINDEX_Lookback(optInTimePeriod) result(ta_ret)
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
end function TA_MAXINDEX_Lookback

integer function TA_MAXINDEX(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outInteger) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   integer, intent(inout) :: outInteger(0:)
   real(dp) :: highest
   real(dp) :: tmp
   integer :: outIdx
   integer :: nbInitialElementNeeded
   integer :: trailingIdx
   integer :: today
   integer :: i
   integer :: highestIdx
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
   do while (today <= endIdx)
      tmp = inReal(today)
      if (highestIdx < trailingIdx) then
         highestIdx = today
         highest = tmp
         i = today
         do while (i > trailingIdx)
            i = i - 1
            tmp = inReal(i)
            if (tmp > highest) then
               highestIdx = i
               highest = tmp
            end if
         end do
      else if (tmp >= highest) then
         highestIdx = today
         highest = tmp
      end if
      outInteger(outIdx) = highestIdx
      outIdx = outIdx + 1
      trailingIdx = trailingIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MAXINDEX

end module ta_func_maxindex
