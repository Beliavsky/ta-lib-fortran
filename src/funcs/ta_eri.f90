!> Elder Ray Index (Bull Power / Bear Power) (Momentum Indicators): TA-Lib's TA_ERI,
!> translated from its C source (src/ta_func/ta_ERI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_eri
use ta_common
use ta_defs
use ta_func_ema
implicit none
private
public :: TA_ERI_Lookback, TA_ERI

contains

integer function TA_ERI_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 13
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_EMA_Lookback(optInTimePeriod)
   return
end function TA_ERI_Lookback

integer function TA_ERI(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, outBegIdx, outNBElement, outBullPower,  &
   outBearPower) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outBullPower(0:)
   real(dp), intent(inout) :: outBearPower(0:)
   integer :: outIdx
   integer :: today
   integer :: lookbackTotal
   integer :: i
   real(dp) :: prevMA
   real(dp) :: tempReal
   real(dp) :: k
   real(dp) :: beta
   real(dp) :: tempHT
   real(dp) :: tempLT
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
      optInTimePeriod = 13
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_ERI_Lookback(optInTimePeriod)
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
      outIdx = 0
      today = startIdx
      do while (today <= endIdx)
         tempHT = inHigh(today)
         tempLT = inLow(today)
         tempReal = inClose(today)
         outBullPower(outIdx) = tempHT - tempReal
         outBearPower(outIdx) = tempLT - tempReal
         outIdx = outIdx + 1
         today = today + 1
      end do
      outBegIdx = startIdx
      outNBElement = outIdx
      ta_ret = TA_SUCCESS
      return
   end if
   beta = real((optInTimePeriod - 1), dp) / real((optInTimePeriod + 1), dp)
   k = 1.0_dp - beta
   if (beta < 0.5_dp) then
      beta = 1.0_dp - k
   end if
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      prevMA = inClose(0)
      today = 1
   else
      today = startIdx - lookbackTotal
      i = optInTimePeriod
      tempReal = 0.0_dp
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         tempReal = tempReal + inClose(today)
         today = today + 1
      end do
      prevMA = tempReal / optInTimePeriod
   end if
   do while (today <= startIdx)
      prevMA = ieee_fma(beta, prevMA, (k * inClose(today)))
      today = today + 1
   end do
   tempHT = inHigh(startIdx)
   tempLT = inLow(startIdx)
   outBullPower(0) = tempHT - prevMA
   outBearPower(0) = tempLT - prevMA
   outIdx = 1
   do while (today <= endIdx)
      prevMA = ieee_fma(beta, prevMA, (k * inClose(today)))
      tempHT = inHigh(today)
      tempLT = inLow(today)
      outBullPower(outIdx) = tempHT - prevMA
      outBearPower(outIdx) = tempLT - prevMA
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_ERI

end module ta_func_eri
