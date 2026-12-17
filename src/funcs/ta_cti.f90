!> Correlation Trend Indicator (Momentum Indicators): TA-Lib's TA_CTI,
!> translated from its C source (src/ta_func/ta_CTI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cti
use ta_common
use ta_defs
implicit none
private
public :: TA_CTI_Lookback, TA_CTI

contains

integer function TA_CTI_Lookback(optInTimePeriod) result(ta_ret)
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
end function TA_CTI_Lookback

integer function TA_CTI(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: sumX
   real(dp) :: sumX2
   real(dp) :: sumXY
   real(dp) :: x
   real(dp) :: trailingX
   real(dp) :: peakX2
   real(dp) :: shift
   real(dp) :: ssX
   real(dp) :: spXY
   real(dp) :: tempReal
   real(dp) :: invPeriod
   real(dp) :: dPeriod
   real(dp) :: sumY
   real(dp) :: ssY
   integer :: lookbackTotal
   integer :: outIdx
   integer :: today
   integer :: trailingIdx
   integer :: windowStart
   integer :: j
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
   dPeriod = real(optInTimePeriod, dp)
   invPeriod = 1.0_dp / dPeriod
   sumY = (dPeriod * (dPeriod - 1.0_dp)) * 0.5_dp
   ssY = (dPeriod * ((dPeriod * dPeriod) - 1.0_dp)) / 12.0_dp
   shift = inReal(trailingIdx)
   sumXY = 0.0_dp
   sumX2 = sumXY
   sumX = sumX2
   do j = trailingIdx, startIdx - 1
      x = inReal(j) - shift
      sumX = sumX + x
      sumX2 = sumX2 + (x * x)
      sumXY = sumXY + (x * real((startIdx - j), dp))
   end do
   today = startIdx
   outIdx = 0
   barsSinceReseed = 32 * optInTimePeriod
   peakX2 = sumX2
   do
      x = inReal(today) - shift
      sumX = sumX + x
      sumX2 = sumX2 + (x * x)
      peakX2 = merge(sumX2, peakX2, (sumX2 > peakX2))
      ssX = sumX2 - ((sumX * sumX) * invPeriod)
      spXY = sumXY - ((sumX * sumY) * invPeriod)
      barsSinceReseed = barsSinceReseed - 1
      if ((ssX < (0.000001_dp * peakX2)) .or. (barsSinceReseed <= 0)) then
         barsSinceReseed = 32 * optInTimePeriod
         windowStart = today - lookbackTotal
         tempReal = 0.0_dp
         do j = windowStart, today
            tempReal = tempReal + inReal(j)
         end do
         shift = tempReal * invPeriod
         sumXY = 0.0_dp
         sumX2 = sumXY
         sumX = sumX2
         do j = windowStart, today
            x = inReal(j) - shift
            sumX = sumX + x
            sumX2 = sumX2 + (x * x)
            sumXY = sumXY + (x * real((today - j), dp))
         end do
         if ((sumX2 - ((sumX * sumX) * invPeriod)) < (0.000001_dp * sumX2)) then
            shift = inReal(today)
            sumXY = 0.0_dp
            sumX2 = sumXY
            sumX = sumX2
            do j = windowStart, today
               x = inReal(j) - shift
               sumX = sumX + x
               sumX2 = sumX2 + (x * x)
               sumXY = sumXY + (x * real((today - j), dp))
            end do
         end if
         peakX2 = sumX2
         ssX = sumX2 - ((sumX * sumX) * invPeriod)
         spXY = sumXY - ((sumX * sumY) * invPeriod)
      end if
      trailingX = inReal(trailingIdx) - shift
      trailingIdx = trailingIdx + 1
      if ((ssX > (0.00000000000001_dp * sumX2)) .and. ((ssX * ssY) > 0.0_dp)) then
         tempReal = (-spXY) / sqrt((ssX * ssY))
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
      sumXY = (sumXY + sumX) - (dPeriod * trailingX)
      sumX = sumX - trailingX
      sumX2 = sumX2 - (trailingX * trailingX)
      today = today + 1
      if (.not. (today <= endIdx)) exit
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CTI

end module ta_func_cti
