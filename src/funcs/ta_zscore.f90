!> Z-Score (Statistic Functions): TA-Lib's TA_ZSCORE,
!> translated from its C source (src/ta_func/ta_ZSCORE.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_zscore
use ta_common
use ta_defs
implicit none
private
public :: TA_ZSCORE_Lookback, TA_ZSCORE

contains

integer function TA_ZSCORE_Lookback(optInTimePeriod) result(ta_ret)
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
end function TA_ZSCORE_Lookback

integer function TA_ZSCORE(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: x
   real(dp) :: numer
   real(dp) :: tempReal
   real(dp) :: shift
   real(dp) :: periodTotal1
   real(dp) :: periodTotal2
   real(dp) :: meanValue1
   real(dp) :: variance
   real(dp) :: invPeriod
   real(dp) :: peakTotal2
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
   peakTotal2 = periodTotal2
   do
      x = inReal(i)
      tempReal = x - shift
      periodTotal1 = periodTotal1 + tempReal
      tempReal = tempReal * tempReal
      periodTotal2 = periodTotal2 + tempReal
      peakTotal2 = merge(periodTotal2, peakTotal2, (periodTotal2 > peakTotal2))
      meanValue1 = periodTotal1 * invPeriod
      variance = (periodTotal2 * invPeriod) - (meanValue1 * meanValue1)
      numer = (x - shift) - meanValue1
      tempReal = inReal(trailingIdx) - shift
      periodTotal1 = periodTotal1 - tempReal
      tempReal = tempReal * tempReal
      periodTotal2 = periodTotal2 - tempReal
      trailingIdx = trailingIdx + 1
      barsSinceReseed = barsSinceReseed - 1
      if ((variance < (0.000001_dp * (peakTotal2 * invPeriod))) .or. (barsSinceReseed <= 0)) then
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
         peakTotal2 = periodTotal2
         if (variance < (0.000000000001_dp * (periodTotal2 * invPeriod))) then
            variance = 0.0_dp
         end if
         numer = (x - shift) - meanValue1
         tempReal = inReal(windowStart) - shift
         periodTotal1 = periodTotal1 - tempReal
         tempReal = tempReal * tempReal
         periodTotal2 = periodTotal2 - tempReal
      end if
      outReal(outIdx) = merge(0.0_dp, (numer / sqrt(variance)), (variance == 0.0_dp))
      outIdx = outIdx + 1
      i = i + 1
      if (.not. (i <= endIdx)) exit
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_ZSCORE

end module ta_func_zscore
