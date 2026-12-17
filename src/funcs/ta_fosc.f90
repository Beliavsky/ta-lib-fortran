!> Forecast Oscillator (Momentum Indicators): TA-Lib's TA_FOSC,
!> translated from its C source (src/ta_func/ta_FOSC.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_fosc
use ta_common
use ta_defs
implicit none
private
public :: TA_FOSC_Lookback, TA_FOSC

contains

integer function TA_FOSC_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 5
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_FOSC_Lookback

integer function TA_FOSC(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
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
   real(dp) :: closeValue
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
      optInTimePeriod = 5
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_FOSC_Lookback(optInTimePeriod)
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
      tempValue1 = inReal(((today - 1) - i))
      SumY = SumY + tempValue1
      SumXY = SumXY + (real(i, dp) * tempValue1)
      sumAbs = sumAbs + abs(tempValue1)
   end do
   m = ((optInTimePeriod * SumXY) - (SumX * SumY)) / Divisor
   b = (SumY - (m * SumX)) / real(optInTimePeriod, dp)
   barsSinceReseed = 32 * optInTimePeriod
   trailingValue = inReal(trailingIdx)
   trailingIdx = trailingIdx + 1
   closeValue = inReal(today)
   if (closeValue /= 0.0_dp) then
      outReal(outIdx) = (100.0_dp * (closeValue - ieee_fma(m, real(optInTimePeriod, dp), b))) / closeValue
      outIdx = outIdx + 1
   else
      outReal(outIdx) = 0.0_dp
      outIdx = outIdx + 1
   end if
   today = today + 1
   do while (today <= endIdx)
      weightedTrailing = real(optInTimePeriod, dp) * trailingValue
      SumXY = (SumXY + SumY) - weightedTrailing
      SumY = (SumY - trailingValue) + inReal((today - 1))
      sumAbs = (sumAbs - abs(trailingValue)) + abs(inReal((today - 1)))
      barsSinceReseed = barsSinceReseed - 1
      if ((barsSinceReseed <= 0) .or. (abs(weightedTrailing) > (100.0_dp * sumAbs))) then
         barsSinceReseed = 32 * optInTimePeriod
         windowStart = today - lookbackTotal
         SumY = 0
         SumXY = 0
         sumAbs = 0
         tempValue2 = real((optInTimePeriod - 1), dp)
         do j = windowStart, today - 1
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
      closeValue = inReal(today)
      if (closeValue /= 0.0_dp) then
         outReal(outIdx) = (100.0_dp * (closeValue - ieee_fma(m, real(optInTimePeriod, dp), b))) / closeValue
         outIdx = outIdx + 1
      else
         outReal(outIdx) = 0.0_dp
         outIdx = outIdx + 1
      end if
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_FOSC

end module ta_func_fosc
