!> Linear Regression (Statistic Functions): TA-Lib's TA_LINEARREG,
!> translated from its C source (src/ta_func/ta_LINEARREG.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_linearreg
use ta_common
use ta_defs
implicit none
private
public :: TA_LINEARREG_Lookback, TA_LINEARREG

contains

integer function TA_LINEARREG_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_LINEARREG_Lookback

integer function TA_LINEARREG(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: outIdx
   integer :: today
   integer :: lookbackTotal
   integer :: trailingIdx
   real(dp) :: SumX
   real(dp) :: SumXY
   real(dp) :: SumY
   real(dp) :: SumXSqr
   real(dp) :: Divisor
   real(dp) :: m
   real(dp) :: b
   integer :: i
   integer :: j
   integer :: windowStart
   integer :: barsSinceReseed
   real(dp) :: tempValue1
   real(dp) :: tempValue2
   real(dp) :: trailingValue
   real(dp) :: weightedTrailing
   real(dp) :: sumAbs
   logical :: ta_cond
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
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_LINEARREG_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   today = startIdx
   trailingIdx = startIdx - lookbackTotal
   SumX = (real(optInTimePeriod, dp) * (optInTimePeriod - 1)) * 0.5_dp
   SumXSqr = ((real(optInTimePeriod, dp) * (optInTimePeriod - 1)) * ((2 * optInTimePeriod) - 1)) / 6.0_dp
   Divisor = (SumX * SumX) - (optInTimePeriod * SumXSqr)
   SumXY = 0
   SumY = 0
   sumAbs = 0
   i = optInTimePeriod
   do
      ta_cond = i /= 0
      i = i - 1
      if (.not. ta_cond) exit
      tempValue1 = inReal((today - i))
      SumY = SumY + tempValue1
      SumXY = SumXY + (real(i, dp) * tempValue1)
      sumAbs = sumAbs + abs(tempValue1)
   end do
   m = ((optInTimePeriod * SumXY) - (SumX * SumY)) / Divisor
   b = (SumY - (m * SumX)) / real(optInTimePeriod, dp)
   barsSinceReseed = 32 * optInTimePeriod
   trailingValue = inReal(trailingIdx)
   trailingIdx = trailingIdx + 1
   outReal(outIdx) = ieee_fma(m, real((optInTimePeriod - 1), dp), b)
   outIdx = outIdx + 1
   today = today + 1
   do while (today <= endIdx)
      weightedTrailing = real(optInTimePeriod, dp) * trailingValue
      SumXY = (SumXY + SumY) - weightedTrailing
      SumY = (SumY - trailingValue) + inReal(today)
      sumAbs = (sumAbs - abs(trailingValue)) + abs(inReal(today))
      barsSinceReseed = barsSinceReseed - 1
      if ((barsSinceReseed <= 0) .or. (abs(weightedTrailing) > (100.0_dp * sumAbs))) then
         barsSinceReseed = 32 * optInTimePeriod
         windowStart = today - lookbackTotal
         SumY = 0
         SumXY = 0
         sumAbs = 0
         tempValue2 = real(lookbackTotal, dp)
         do j = windowStart, today
            tempValue1 = inReal(j)
            SumY = SumY + tempValue1
            SumXY = SumXY + (tempValue2 * tempValue1)
            sumAbs = sumAbs + abs(tempValue1)
            tempValue2 = tempValue2 - 1.0_dp
         end do
      end if
      m = ((optInTimePeriod * SumXY) - (SumX * SumY)) / Divisor
      b = (SumY - (m * SumX)) / real(optInTimePeriod, dp)
      trailingValue = inReal(trailingIdx)
      trailingIdx = trailingIdx + 1
      outReal(outIdx) = ieee_fma(m, real((optInTimePeriod - 1), dp), b)
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_LINEARREG

end module ta_func_linearreg
