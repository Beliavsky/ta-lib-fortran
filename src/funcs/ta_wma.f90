!> Weighted Moving Average (Overlap Studies): TA-Lib's TA_WMA,
!> translated from its C source (src/ta_func/ta_WMA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_wma
use ta_common
use ta_defs
implicit none
private
public :: TA_WMA_Lookback, TA_WMA

contains

integer function TA_WMA_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 30
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_WMA_Lookback

integer function TA_WMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: inIdx
   integer :: outIdx
   integer :: i
   integer :: trailingIdx
   integer :: j
   integer :: runEndIdx
   real(dp) :: periodSum
   real(dp) :: periodSub
   real(dp) :: tempReal
   real(dp) :: trailingValue
   real(dp) :: weight
   real(dp) :: newestWeight
   real(dp) :: divider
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
      optInTimePeriod = 30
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
   if (optInTimePeriod == 1) then
      outBegIdx = startIdx
      outNBElement = (endIdx - startIdx) + 1
      inIdx = startIdx
      do i = 0, outNBElement - 1
         outReal(i) = inReal(inIdx)
         inIdx = inIdx + 1
      end do
      ta_ret = TA_SUCCESS
      return
   end if
   newestWeight = real(optInTimePeriod, dp)
   divider = (real(optInTimePeriod, dp) * (optInTimePeriod + 1)) / 2.0_dp
   outIdx = 0
   trailingIdx = startIdx - lookbackTotal
   inIdx = startIdx
   do while (inIdx <= endIdx)
      periodSub = 0.0_dp
      periodSum = 0.0_dp
      weight = 1.0_dp
      do j = (inIdx - lookbackTotal), inIdx
         tempReal = inReal(j)
         periodSub = periodSub + tempReal
         periodSum = periodSum + (tempReal * weight)
         weight = weight + 1
      end do
      runEndIdx = (inIdx + (6 * optInTimePeriod)) - 1
      if (runEndIdx > endIdx) then
         runEndIdx = endIdx
      end if
      trailingValue = inReal(trailingIdx)
      trailingIdx = trailingIdx + 1
      outReal(outIdx) = periodSum / divider
      outIdx = outIdx + 1
      inIdx = inIdx + 1
      do while (inIdx <= runEndIdx)
         tempReal = inReal(inIdx)
         inIdx = inIdx + 1
         periodSum = periodSum - (periodSub - (tempReal * newestWeight))
         periodSub = periodSub + (tempReal - trailingValue)
         trailingValue = inReal(trailingIdx)
         trailingIdx = trailingIdx + 1
         outReal(outIdx) = periodSum / divider
         outIdx = outIdx + 1
      end do
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_WMA

end module ta_func_wma
