!> Relative Volatility Index (Volatility Indicators): TA-Lib's TA_RVI,
!> translated from its C source (src/ta_func/ta_RVI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_rvi
use ta_common
use ta_defs
implicit none
private
public :: TA_RVI_Lookback, TA_RVI

contains

integer function TA_RVI_Lookback(optInTimePeriod, optInStdDevPeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   integer, value :: optInStdDevPeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInStdDevPeriod == TA_INTEGER_DEFAULT) then
      optInStdDevPeriod = 10
   else if ((optInStdDevPeriod < 2) .or. (optInStdDevPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = ((optInStdDevPeriod - 1) + (optInTimePeriod - 1)) + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_RVI),  &
      merge(merge((10 * optInTimePeriod), 0, (optInTimePeriod > 1)), merge((19 * optInTimePeriod), 0, (optInTimePeriod > 1)),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_RVI) == (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_RVI) <=  &
      100000000))
   return
end function TA_RVI_Lookback

integer function TA_RVI(startIdx, endIdx, inReal, optInTimePeriod, optInStdDevPeriod, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, value :: optInStdDevPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: tempReal
   real(dp) :: shift
   real(dp) :: periodTotal1
   real(dp) :: periodTotal2
   real(dp) :: meanValue1
   real(dp) :: variance
   real(dp) :: peakTotal2
   real(dp) :: invPeriod
   real(dp) :: sigma
   real(dp) :: delta
   real(dp) :: upValue
   real(dp) :: dnValue
   real(dp) :: upTotal
   real(dp) :: dnTotal
   real(dp) :: prevUp
   real(dp) :: prevDn
   real(dp) :: wAlpha
   real(dp) :: wBeta
   real(dp) :: total
   integer :: i
   integer :: j
   integer :: outIdx
   integer :: today
   integer :: anchorIdx
   integer :: trailingIdx
   integer :: windowStart
   integer :: barsSinceReseed
   integer :: nbInitialElementNeeded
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
      optInTimePeriod = 14
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInStdDevPeriod == TA_INTEGER_DEFAULT) then
      optInStdDevPeriod = 10
   else if ((optInStdDevPeriod < 2) .or. (optInStdDevPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_RVI_Lookback(optInTimePeriod, optInStdDevPeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   wBeta = real((optInTimePeriod - 1), dp) / real(optInTimePeriod, dp)
   wAlpha = 1.0_dp - wBeta
   nbInitialElementNeeded = optInStdDevPeriod - 1
   invPeriod = 1.0_dp / real(optInStdDevPeriod, dp)
   anchorIdx = startIdx - lookbackTotal
   trailingIdx = anchorIdx
   shift = inReal(anchorIdx)
   periodTotal1 = 0.0_dp
   periodTotal2 = 0.0_dp
   today = anchorIdx + nbInitialElementNeeded
   do j = anchorIdx, today - 1
      tempReal = inReal(j) - shift
      periodTotal1 = periodTotal1 + tempReal
      tempReal = tempReal * tempReal
      periodTotal2 = periodTotal2 + tempReal
   end do
   barsSinceReseed = 32 * optInStdDevPeriod
   peakTotal2 = periodTotal2
   upTotal = 0.0_dp
   dnTotal = 0.0_dp
   do i = optInTimePeriod, 0 + 1, -1
      tempReal = inReal(today) - shift
      periodTotal1 = periodTotal1 + tempReal
      tempReal = tempReal * tempReal
      periodTotal2 = periodTotal2 + tempReal
      peakTotal2 = merge(periodTotal2, peakTotal2, (periodTotal2 > peakTotal2))
      meanValue1 = periodTotal1 * invPeriod
      variance = (periodTotal2 * invPeriod) - (meanValue1 * meanValue1)
      tempReal = inReal(trailingIdx) - shift
      periodTotal1 = periodTotal1 - tempReal
      tempReal = tempReal * tempReal
      periodTotal2 = periodTotal2 - tempReal
      trailingIdx = trailingIdx + 1
      barsSinceReseed = barsSinceReseed - 1
      if ((variance < (0.000001_dp * (peakTotal2 * invPeriod))) .or. (barsSinceReseed <= 0)) then
         barsSinceReseed = 32 * optInStdDevPeriod
         windowStart = today - nbInitialElementNeeded
         tempReal = 0.0_dp
         do j = windowStart, today
            tempReal = tempReal + inReal(j)
         end do
         shift = tempReal * invPeriod
         periodTotal1 = 0.0_dp
         periodTotal2 = 0.0_dp
         do j = windowStart, today
            tempReal = inReal(j) - shift
            periodTotal1 = periodTotal1 + tempReal
            tempReal = tempReal * tempReal
            periodTotal2 = periodTotal2 + tempReal
         end do
         meanValue1 = periodTotal1 * invPeriod
         variance = (periodTotal2 * invPeriod) - (meanValue1 * meanValue1)
         if (variance < (0.000001_dp * (periodTotal2 * invPeriod))) then
            shift = inReal(today)
            periodTotal1 = 0.0_dp
            periodTotal2 = 0.0_dp
            do j = windowStart, today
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
         tempReal = inReal(windowStart) - shift
         periodTotal1 = periodTotal1 - tempReal
         tempReal = tempReal * tempReal
         periodTotal2 = periodTotal2 - tempReal
      end if
      sigma = sqrt(variance)
      delta = inReal(today) - inReal((today - 1))
      if (delta > 0.0_dp) then
         upTotal = upTotal + sigma
      else if (delta < 0.0_dp) then
         dnTotal = dnTotal + sigma
      end if
      today = today + 1
   end do
   prevUp = upTotal / optInTimePeriod
   prevDn = dnTotal / optInTimePeriod
   i = lookbackTotal - ((optInStdDevPeriod - 1) + (optInTimePeriod - 1))
   do while (i /= 0)
      tempReal = inReal(today) - shift
      periodTotal1 = periodTotal1 + tempReal
      tempReal = tempReal * tempReal
      periodTotal2 = periodTotal2 + tempReal
      peakTotal2 = merge(periodTotal2, peakTotal2, (periodTotal2 > peakTotal2))
      meanValue1 = periodTotal1 * invPeriod
      variance = (periodTotal2 * invPeriod) - (meanValue1 * meanValue1)
      tempReal = inReal(trailingIdx) - shift
      periodTotal1 = periodTotal1 - tempReal
      tempReal = tempReal * tempReal
      periodTotal2 = periodTotal2 - tempReal
      trailingIdx = trailingIdx + 1
      barsSinceReseed = barsSinceReseed - 1
      if ((variance < (0.000001_dp * (peakTotal2 * invPeriod))) .or. (barsSinceReseed <= 0)) then
         barsSinceReseed = 32 * optInStdDevPeriod
         windowStart = today - nbInitialElementNeeded
         tempReal = 0.0_dp
         do j = windowStart, today
            tempReal = tempReal + inReal(j)
         end do
         shift = tempReal * invPeriod
         periodTotal1 = 0.0_dp
         periodTotal2 = 0.0_dp
         do j = windowStart, today
            tempReal = inReal(j) - shift
            periodTotal1 = periodTotal1 + tempReal
            tempReal = tempReal * tempReal
            periodTotal2 = periodTotal2 + tempReal
         end do
         meanValue1 = periodTotal1 * invPeriod
         variance = (periodTotal2 * invPeriod) - (meanValue1 * meanValue1)
         if (variance < (0.000001_dp * (periodTotal2 * invPeriod))) then
            shift = inReal(today)
            periodTotal1 = 0.0_dp
            periodTotal2 = 0.0_dp
            do j = windowStart, today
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
         tempReal = inReal(windowStart) - shift
         periodTotal1 = periodTotal1 - tempReal
         tempReal = tempReal * tempReal
         periodTotal2 = periodTotal2 - tempReal
      end if
      sigma = sqrt(variance)
      delta = inReal(today) - inReal((today - 1))
      upValue = 0.0_dp
      dnValue = 0.0_dp
      if (delta > 0.0_dp) then
         upValue = sigma
      else if (delta < 0.0_dp) then
         dnValue = sigma
      end if
      prevUp = ieee_fma(wBeta, prevUp, (wAlpha * upValue))
      prevDn = ieee_fma(wBeta, prevDn, (wAlpha * dnValue))
      today = today + 1
      i = i - 1
   end do
   total = prevUp + prevDn
   outReal(0) = merge(50.0_dp, (100.0_dp * (prevUp / total)), (total == 0.0_dp))
   outIdx = 1
   do while (today <= endIdx)
      tempReal = inReal(today) - shift
      periodTotal1 = periodTotal1 + tempReal
      tempReal = tempReal * tempReal
      periodTotal2 = periodTotal2 + tempReal
      peakTotal2 = merge(periodTotal2, peakTotal2, (periodTotal2 > peakTotal2))
      meanValue1 = periodTotal1 * invPeriod
      variance = (periodTotal2 * invPeriod) - (meanValue1 * meanValue1)
      tempReal = inReal(trailingIdx) - shift
      periodTotal1 = periodTotal1 - tempReal
      tempReal = tempReal * tempReal
      periodTotal2 = periodTotal2 - tempReal
      trailingIdx = trailingIdx + 1
      barsSinceReseed = barsSinceReseed - 1
      if ((variance < (0.000001_dp * (peakTotal2 * invPeriod))) .or. (barsSinceReseed <= 0)) then
         barsSinceReseed = 32 * optInStdDevPeriod
         windowStart = today - nbInitialElementNeeded
         tempReal = 0.0_dp
         do j = windowStart, today
            tempReal = tempReal + inReal(j)
         end do
         shift = tempReal * invPeriod
         periodTotal1 = 0.0_dp
         periodTotal2 = 0.0_dp
         do j = windowStart, today
            tempReal = inReal(j) - shift
            periodTotal1 = periodTotal1 + tempReal
            tempReal = tempReal * tempReal
            periodTotal2 = periodTotal2 + tempReal
         end do
         meanValue1 = periodTotal1 * invPeriod
         variance = (periodTotal2 * invPeriod) - (meanValue1 * meanValue1)
         if (variance < (0.000001_dp * (periodTotal2 * invPeriod))) then
            shift = inReal(today)
            periodTotal1 = 0.0_dp
            periodTotal2 = 0.0_dp
            do j = windowStart, today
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
         tempReal = inReal(windowStart) - shift
         periodTotal1 = periodTotal1 - tempReal
         tempReal = tempReal * tempReal
         periodTotal2 = periodTotal2 - tempReal
      end if
      sigma = sqrt(variance)
      delta = inReal(today) - inReal((today - 1))
      upValue = 0.0_dp
      dnValue = 0.0_dp
      if (delta > 0.0_dp) then
         upValue = sigma
      else if (delta < 0.0_dp) then
         dnValue = sigma
      end if
      prevUp = ieee_fma(wBeta, prevUp, (wAlpha * upValue))
      prevDn = ieee_fma(wBeta, prevDn, (wAlpha * dnValue))
      total = prevUp + prevDn
      outReal(outIdx) = merge(50.0_dp, (100.0_dp * (prevUp / total)), (total == 0.0_dp))
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_RVI

end module ta_func_rvi
