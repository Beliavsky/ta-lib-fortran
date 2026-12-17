!> Normalized Average True Range (Volatility Indicators): TA-Lib's TA_NATR,
!> translated from its C source (src/ta_func/ta_NATR.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_natr
use ta_common
use ta_defs
implicit none
private
public :: TA_NATR_Lookback, TA_NATR

contains

integer function TA_NATR_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_NATR), merge(merge((10 * optInTimePeriod), 0,  &
      (optInTimePeriod > 1)), merge((19 * optInTimePeriod), 0, (optInTimePeriod > 1)),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_NATR) == (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_NATR) <=  &
      100000000))
   return
end function TA_NATR_Lookback

integer function TA_NATR(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: i
   integer :: outIdx
   integer :: today
   integer :: lookbackTotal
   integer :: nbATR
   real(dp) :: prevATR
   real(dp) :: periodTotal
   real(dp) :: tempValue
   real(dp) :: wAlpha
   real(dp) :: wBeta
   real(dp) :: val2
   real(dp) :: val3
   real(dp) :: greatest
   real(dp) :: tempCY
   real(dp) :: tempLT
   real(dp) :: tempHT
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
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_NATR_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   wBeta = real((optInTimePeriod - 1), dp) / real(optInTimePeriod, dp)
   wAlpha = 1.0_dp - wBeta
   today = (startIdx - lookbackTotal) + 1
   periodTotal = 0.0_dp
   i = optInTimePeriod
   do
      ta_cond = i > 0
      i = i - 1
      if (.not. ta_cond) exit
      tempLT = inLow(today)
      tempHT = inHigh(today)
      tempCY = inClose((today - 1))
      greatest = tempHT - tempLT
      val2 = abs((tempCY - tempHT))
      if (val2 > greatest) then
         greatest = val2
      end if
      val3 = abs((tempCY - tempLT))
      if (val3 > greatest) then
         greatest = val3
      end if
      periodTotal = periodTotal + greatest
      today = today + 1
   end do
   prevATR = periodTotal / optInTimePeriod
   i = lookbackTotal - optInTimePeriod
   do while (i /= 0)
      tempLT = inLow(today)
      tempHT = inHigh(today)
      tempCY = inClose((today - 1))
      greatest = tempHT - tempLT
      val2 = abs((tempCY - tempHT))
      if (val2 > greatest) then
         greatest = val2
      end if
      val3 = abs((tempCY - tempLT))
      if (val3 > greatest) then
         greatest = val3
      end if
      prevATR = ieee_fma(wBeta, prevATR, (wAlpha * greatest))
      today = today + 1
      i = i - 1
   end do
   outIdx = 1
   if (optInTimePeriod <= 1) then
      outReal(0) = prevATR
   else
      tempValue = inClose(startIdx)
      if (tempValue /= 0.0_dp) then
         outReal(0) = (prevATR / tempValue) * 100.0_dp
      else
         outReal(0) = 0.0_dp
      end if
   end if
   nbATR = (endIdx - startIdx) + 1
   do
      nbATR = nbATR - 1
      ta_cond = nbATR /= 0
      if (.not. ta_cond) exit
      tempLT = inLow(today)
      tempHT = inHigh(today)
      tempCY = inClose((today - 1))
      greatest = tempHT - tempLT
      val2 = abs((tempCY - tempHT))
      if (val2 > greatest) then
         greatest = val2
      end if
      val3 = abs((tempCY - tempLT))
      if (val3 > greatest) then
         greatest = val3
      end if
      prevATR = ieee_fma(wBeta, prevATR, (wAlpha * greatest))
      if (optInTimePeriod <= 1) then
         outReal(outIdx) = prevATR
      else
         tempValue = inClose(today)
         if (tempValue /= 0.0_dp) then
            outReal(outIdx) = (prevATR / tempValue) * 100.0_dp
         else
            outReal(outIdx) = 0.0_dp
         end if
      end if
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_NATR

end module ta_func_natr
