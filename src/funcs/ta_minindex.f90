!> Index of lowest value over a specified period (Math Operators): TA-Lib's TA_MININDEX,
!> translated from its C source (src/ta_func/ta_MININDEX.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_minindex
use ta_common
use ta_defs
implicit none
private
public :: TA_MININDEX_Lookback, TA_MININDEX

contains

integer function TA_MININDEX_Lookback(optInTimePeriod) result(ta_ret)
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
end function TA_MININDEX_Lookback

integer function TA_MININDEX(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outInteger) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   integer, intent(inout) :: outInteger(0:)
   real(dp) :: lowest
   real(dp) :: tmp
   integer :: outIdx
   integer :: nbInitialElementNeeded
   integer :: trailingIdx
   integer :: lowestIdx
   integer :: today
   integer :: i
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
   lowestIdx = -1
   lowest = 0.0_dp
   do while (today <= endIdx)
      tmp = inReal(today)
      if (lowestIdx < trailingIdx) then
         lowestIdx = today
         lowest = tmp
         i = today
         do while (i > trailingIdx)
            i = i - 1
            tmp = inReal(i)
            if (tmp < lowest) then
               lowestIdx = i
               lowest = tmp
            end if
         end do
      else if (tmp <= lowest) then
         lowestIdx = today
         lowest = tmp
      end if
      outInteger(outIdx) = lowestIdx
      outIdx = outIdx + 1
      trailingIdx = trailingIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MININDEX

end module ta_func_minindex
