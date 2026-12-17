!> SuperTrend (Overlap Studies): TA-Lib's TA_SUPERTREND,
!> translated from its C source (src/ta_func/ta_SUPERTREND.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_supertrend
use ta_common
use ta_defs
use ta_func_atr
implicit none
private
public :: TA_SUPERTREND_Lookback, TA_SUPERTREND

contains

integer function TA_SUPERTREND_Lookback(optInTimePeriod, optInMultiplier) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInMultiplier
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInMultiplier == (-4e+37_dp)) then
      optInMultiplier = 3
   else if (.not. ((optInMultiplier >= 0e0_dp) .and. (optInMultiplier <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_ATR_Lookback(optInTimePeriod)
   return
end function TA_SUPERTREND_Lookback

integer function TA_SUPERTREND(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, optInMultiplier, outBegIdx,  &
   outNBElement, outSupertrend, outTrend) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInMultiplier
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outSupertrend(0:)
   integer, intent(inout) :: outTrend(0:)
   integer :: i
   integer :: today
   integer :: outIdx
   integer :: lookbackTotal
   integer :: isUptrend
   real(dp) :: prevATR
   real(dp) :: periodTotal
   real(dp) :: wAlpha
   real(dp) :: wBeta
   real(dp) :: val2
   real(dp) :: val3
   real(dp) :: greatest
   real(dp) :: tempCY
   real(dp) :: tempLT
   real(dp) :: tempHT
   real(dp) :: medianPrice
   real(dp) :: band
   real(dp) :: basicUpper
   real(dp) :: basicLower
   real(dp) :: finalUpper
   real(dp) :: finalLower
   real(dp) :: closeToday
   real(dp) :: prevClose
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
      optInTimePeriod = 10
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInMultiplier == (-4e+37_dp)) then
      optInMultiplier = 3
   else if (.not. ((optInMultiplier >= 0e0_dp) .and. (optInMultiplier <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_SUPERTREND_Lookback(optInTimePeriod, optInMultiplier)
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
   medianPrice = (inHigh(startIdx) + inLow(startIdx)) / 2.0_dp
   band = optInMultiplier * prevATR
   finalUpper = medianPrice + band
   finalLower = medianPrice - band
   isUptrend = 1
   prevClose = inClose(startIdx)
   outSupertrend(0) = finalLower
   outTrend(0) = 1
   outIdx = 1
   today = startIdx + 1
   do while (today <= endIdx)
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
      medianPrice = (tempHT + tempLT) / 2.0_dp
      band = optInMultiplier * prevATR
      basicUpper = medianPrice + band
      basicLower = medianPrice - band
      if ((basicUpper < finalUpper) .or. (prevClose > finalUpper)) then
         finalUpper = basicUpper
      end if
      if ((basicLower > finalLower) .or. (prevClose < finalLower)) then
         finalLower = basicLower
      end if
      closeToday = inClose(today)
      if (isUptrend /= 0) then
         if (closeToday < finalLower) then
            isUptrend = 0
         end if
      else if (closeToday > finalUpper) then
         isUptrend = 1
      end if
      if (isUptrend /= 0) then
         outSupertrend(outIdx) = finalLower
         outTrend(outIdx) = 1
      else
         outSupertrend(outIdx) = finalUpper
         outTrend(outIdx) = -1
      end if
      prevClose = closeToday
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_SUPERTREND

end module ta_func_supertrend
