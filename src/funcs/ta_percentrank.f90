!> Percent Rank (Statistic Functions): TA-Lib's TA_PERCENTRANK,
!> translated from its C source (src/ta_func/ta_PERCENTRANK.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_percentrank
use ta_common
use ta_defs
implicit none
private
public :: TA_PERCENTRANK_Lookback, TA_PERCENTRANK

contains

integer function TA_PERCENTRANK_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 100
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_PERCENTRANK_Lookback

integer function TA_PERCENTRANK(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: today
   integer :: outIdx
   integer :: lookbackTotal
   integer :: i
   integer :: count
   real(dp) :: current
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
      optInTimePeriod = 100
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_PERCENTRANK_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   today = startIdx
   do while (today <= endIdx)
      current = inReal(today)
      count = 0
      do i = optInTimePeriod, 1, -1
         if (inReal((today - i)) < current) then
            count = count + 1
         end if
      end do
      outReal(outIdx) = (real(count, dp) / real(optInTimePeriod, dp)) * 100.0_dp
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_PERCENTRANK

end module ta_func_percentrank
