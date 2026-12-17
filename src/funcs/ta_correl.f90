!> Pearson's Correlation Coefficient (r) (Statistic Functions): TA-Lib's TA_CORREL,
!> translated from its C source (src/ta_func/ta_CORREL.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_correl
use ta_common
use ta_defs
implicit none
private
public :: TA_CORREL_Lookback, TA_CORREL

contains

integer function TA_CORREL_Lookback(optInTimePeriod) result(ta_ret)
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
end function TA_CORREL_Lookback

integer function TA_CORREL(startIdx, endIdx, inReal0, inReal1, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal0(0:)
   real(dp), intent(in) :: inReal1(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: sumXY
   real(dp) :: sumX
   real(dp) :: sumY
   real(dp) :: sumX2
   real(dp) :: sumY2
   real(dp) :: x
   real(dp) :: y
   real(dp) :: trailingX
   real(dp) :: trailingY
   real(dp) :: shiftX
   real(dp) :: shiftY
   real(dp) :: ssX
   real(dp) :: ssY
   real(dp) :: spXY
   real(dp) :: peakX2
   real(dp) :: peakY2
   real(dp) :: tempReal
   real(dp) :: invPeriod
   integer :: lookbackTotal
   integer :: today
   integer :: trailingIdx
   integer :: outIdx
   integer :: j
   integer :: windowStart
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
      optInTimePeriod = 30
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   invPeriod = 1.0_dp / real(optInTimePeriod, dp)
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
   outBegIdx = startIdx
   trailingIdx = startIdx - lookbackTotal
   shiftX = inReal0(trailingIdx)
   shiftY = inReal1(trailingIdx)
   sumY2 = 0.0_dp
   sumX2 = sumY2
   sumY = sumX2
   sumX = sumY
   sumXY = sumX
   do j = trailingIdx, startIdx - 1
      x = inReal0(j) - shiftX
      sumX = sumX + x
      sumX2 = sumX2 + (x * x)
      y = inReal1(j) - shiftY
      sumXY = sumXY + (x * y)
      sumY = sumY + y
      sumY2 = sumY2 + (y * y)
   end do
   today = startIdx
   outIdx = 0
   barsSinceReseed = 32 * optInTimePeriod
   peakX2 = sumX2
   peakY2 = sumY2
   do
      x = inReal0(today) - shiftX
      sumX = sumX + x
      sumX2 = sumX2 + (x * x)
      y = inReal1(today) - shiftY
      sumXY = sumXY + (x * y)
      sumY = sumY + y
      sumY2 = sumY2 + (y * y)
      peakX2 = merge(sumX2, peakX2, (sumX2 > peakX2))
      peakY2 = merge(sumY2, peakY2, (sumY2 > peakY2))
      ssX = sumX2 - ((sumX * sumX) * invPeriod)
      ssY = sumY2 - ((sumY * sumY) * invPeriod)
      spXY = sumXY - ((sumX * sumY) * invPeriod)
      barsSinceReseed = barsSinceReseed - 1
      if (((ssX < (0.000001_dp * peakX2)) .or. (ssY < (0.000001_dp * peakY2))) .or. (barsSinceReseed <= 0)) then
         barsSinceReseed = 32 * optInTimePeriod
         windowStart = today - lookbackTotal
         tempReal = 0.0_dp
         shiftY = 0.0_dp
         do j = windowStart, today
            tempReal = tempReal + inReal0(j)
            shiftY = shiftY + inReal1(j)
         end do
         shiftX = tempReal * invPeriod
         shiftY = shiftY * invPeriod
         sumY2 = 0.0_dp
         sumX2 = sumY2
         sumY = sumX2
         sumX = sumY
         sumXY = sumX
         do j = windowStart, today
            x = inReal0(j) - shiftX
            sumX = sumX + x
            sumX2 = sumX2 + (x * x)
            y = inReal1(j) - shiftY
            sumXY = sumXY + (x * y)
            sumY = sumY + y
            sumY2 = sumY2 + (y * y)
         end do
         ssX = sumX2 - ((sumX * sumX) * invPeriod)
         ssY = sumY2 - ((sumY * sumY) * invPeriod)
         spXY = sumXY - ((sumX * sumY) * invPeriod)
         if ((ssX < (0.000001_dp * sumX2)) .or. (ssY < (0.000001_dp * sumY2))) then
            if (ssX < (0.000001_dp * sumX2)) then
               shiftX = inReal0(today)
            end if
            if (ssY < (0.000001_dp * sumY2)) then
               shiftY = inReal1(today)
            end if
            sumY2 = 0.0_dp
            sumX2 = sumY2
            sumY = sumX2
            sumX = sumY
            sumXY = sumX
            do j = windowStart, today
               x = inReal0(j) - shiftX
               sumX = sumX + x
               sumX2 = sumX2 + (x * x)
               y = inReal1(j) - shiftY
               sumXY = sumXY + (x * y)
               sumY = sumY + y
               sumY2 = sumY2 + (y * y)
            end do
            ssX = sumX2 - ((sumX * sumX) * invPeriod)
            ssY = sumY2 - ((sumY * sumY) * invPeriod)
            spXY = sumXY - ((sumX * sumY) * invPeriod)
         end if
         peakX2 = sumX2
         peakY2 = sumY2
         if (ssX < 0.0_dp) then
            ssX = 0.0_dp
         end if
         if (ssY < 0.0_dp) then
            ssY = 0.0_dp
         end if
      end if
      trailingX = inReal0(trailingIdx) - shiftX
      trailingY = inReal1(trailingIdx) - shiftY
      trailingIdx = trailingIdx + 1
      if (((ssX > (0.00000000000001_dp * sumX2)) .and. (ssY > (0.00000000000001_dp * sumY2))) .and. ((ssX * ssY) > 0.0_dp)) then
         tempReal = spXY / sqrt((ssX * ssY))
         if (tempReal > 1.0_dp) then
            tempReal = 1.0_dp
         else if (tempReal < (-1.0_dp)) then
            tempReal = -1.0_dp
         end if
         outReal(outIdx) = tempReal
         outIdx = outIdx + 1
      else
         outReal(outIdx) = 0.0_dp
         outIdx = outIdx + 1
      end if
      sumX = sumX - trailingX
      sumX2 = sumX2 - (trailingX * trailingX)
      sumXY = sumXY - (trailingX * trailingY)
      sumY = sumY - trailingY
      sumY2 = sumY2 - (trailingY * trailingY)
      today = today + 1
      if (.not. (today <= endIdx)) exit
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CORREL

end module ta_func_correl
