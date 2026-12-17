!> Variance (Statistic Functions): TA-Lib's TA_VAR,
!> translated from its C source (src/ta_func/ta_VAR.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_var
use ta_common
use ta_defs
implicit none
private
public :: TA_VAR_Lookback, TA_VAR

contains

integer function TA_VAR_Lookback(optInTimePeriod, optInNbDev) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInNbDev
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 5
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInNbDev == (-4e+37_dp)) then
      optInNbDev = 1
   else if (.not. ((optInNbDev >= (-3e+37_dp)) .and. (optInNbDev <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_VAR_Lookback

integer function TA_VAR(startIdx, endIdx, inReal, optInTimePeriod, optInNbDev, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInNbDev
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: tempReal
   real(dp) :: shift
   real(dp) :: periodTotal1
   real(dp) :: periodTotal2
   real(dp) :: meanValue1
   real(dp) :: meanValue2
   real(dp) :: variance
   real(dp) :: invPeriod
   real(dp) :: peakMeanValue2
   integer :: i
   integer :: j
   integer :: outIdx
   integer :: trailingIdx
   integer :: windowStart
   integer :: nbInitialElementNeeded
   integer :: barsSinceReseed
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
      optInTimePeriod = 5
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInNbDev == (-4e+37_dp)) then
      optInNbDev = 1
   else if (.not. ((optInNbDev >= (-3e+37_dp)) .and. (optInNbDev <= 3e+37_dp))) then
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
   invPeriod = 1.0_dp / real(optInTimePeriod, dp)
   trailingIdx = startIdx - nbInitialElementNeeded
   shift = inReal(trailingIdx)
   periodTotal1 = 0.0_dp
   periodTotal2 = 0.0_dp
   do j = trailingIdx, startIdx - 1
      tempReal = inReal(j) - shift
      periodTotal1 = periodTotal1 + tempReal
      tempReal = tempReal * tempReal
      periodTotal2 = periodTotal2 + tempReal
   end do
   i = startIdx
   outIdx = 0
   barsSinceReseed = 32 * optInTimePeriod
   peakMeanValue2 = periodTotal2 * invPeriod
   do
      tempReal = inReal(i) - shift
      periodTotal1 = periodTotal1 + tempReal
      tempReal = tempReal * tempReal
      periodTotal2 = periodTotal2 + tempReal
      meanValue2 = periodTotal2 * invPeriod
      peakMeanValue2 = merge(meanValue2, peakMeanValue2, (meanValue2 > peakMeanValue2))
      meanValue1 = periodTotal1 * invPeriod
      variance = meanValue2 - (meanValue1 * meanValue1)
      tempReal = inReal(trailingIdx) - shift
      periodTotal1 = periodTotal1 - tempReal
      tempReal = tempReal * tempReal
      periodTotal2 = periodTotal2 - tempReal
      trailingIdx = trailingIdx + 1
      barsSinceReseed = barsSinceReseed - 1
      if ((variance < (0.000001_dp * peakMeanValue2)) .or. (barsSinceReseed <= 0)) then
         barsSinceReseed = 32 * optInTimePeriod
         windowStart = i - nbInitialElementNeeded
         tempReal = 0.0_dp
         do j = windowStart, i
            tempReal = tempReal + inReal(j)
         end do
         shift = tempReal * invPeriod
         periodTotal1 = 0.0_dp
         periodTotal2 = 0.0_dp
         do j = windowStart, i
            tempReal = inReal(j) - shift
            periodTotal1 = periodTotal1 + tempReal
            tempReal = tempReal * tempReal
            periodTotal2 = periodTotal2 + tempReal
         end do
         meanValue1 = periodTotal1 * invPeriod
         variance = (periodTotal2 * invPeriod) - (meanValue1 * meanValue1)
         if (variance < (0.000001_dp * (periodTotal2 * invPeriod))) then
            shift = inReal(i)
            periodTotal1 = 0.0_dp
            periodTotal2 = 0.0_dp
            do j = windowStart, i
               tempReal = inReal(j) - shift
               periodTotal1 = periodTotal1 + tempReal
               tempReal = tempReal * tempReal
               periodTotal2 = periodTotal2 + tempReal
            end do
            meanValue1 = periodTotal1 * invPeriod
            variance = (periodTotal2 * invPeriod) - (meanValue1 * meanValue1)
         end if
         peakMeanValue2 = periodTotal2 * invPeriod
         if (variance < (0.000000000001_dp * (periodTotal2 * invPeriod))) then
            variance = 0.0_dp
         end if
         tempReal = inReal(windowStart) - shift
         periodTotal1 = periodTotal1 - tempReal
         tempReal = tempReal * tempReal
         periodTotal2 = periodTotal2 - tempReal
      end if
      outReal(outIdx) = variance
      outIdx = outIdx + 1
      i = i + 1
      if (.not. (i <= endIdx)) exit
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_VAR

end module ta_func_var
