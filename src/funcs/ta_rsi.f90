!> Relative Strength Index (Momentum Indicators): TA-Lib's TA_RSI,
!> translated from its C source (src/ta_func/ta_RSI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_rsi
use ta_common
use ta_defs
implicit none
private
public :: TA_RSI_Lookback, TA_RSI

contains

integer function TA_RSI_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_RSI), merge(merge((10 * optInTimePeriod), 0,  &
      (optInTimePeriod > 1)), merge((19 * optInTimePeriod), 0, (optInTimePeriod > 1)),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_RSI) == (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_RSI) <=  &
      100000000))
   return
end function TA_RSI_Lookback

integer function TA_RSI(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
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
   integer :: i
   real(dp) :: gainDelta
   real(dp) :: invPeriod
   real(dp) :: prevGain
   real(dp) :: prevLoss
   real(dp) :: prevValue
   real(dp) :: tempValue1
   real(dp) :: tempValue2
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
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_RSI_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   invPeriod = 1.0_dp / real(optInTimePeriod, dp)
   today = startIdx - lookbackTotal
   prevValue = inReal(today)
   prevGain = 0.0_dp
   prevLoss = 0.0_dp
   today = today + 1
   do i = optInTimePeriod, 0 + 1, -1
      tempValue1 = inReal(today)
      today = today + 1
      tempValue2 = tempValue1 - prevValue
      gainDelta = merge(tempValue2, 0.0_dp, (tempValue2 > 0.0_dp))
      prevValue = tempValue1
      prevGain = prevGain + gainDelta
      prevLoss = prevLoss + (gainDelta - tempValue2)
   end do
   prevLoss = prevLoss * invPeriod
   prevGain = prevGain * invPeriod
   if (today > startIdx) then
      tempValue1 = prevGain + prevLoss
      if (tempValue1 >= 2.2250738585072014e-308_dp) then
         outReal(outIdx) = 100.0_dp * (prevGain / tempValue1)
         outIdx = outIdx + 1
      else
         outReal(outIdx) = 50.0_dp
         outIdx = outIdx + 1
      end if
   else
      do while (today < startIdx)
         tempValue1 = inReal(today)
         tempValue2 = tempValue1 - prevValue
         gainDelta = merge(tempValue2, 0.0_dp, (tempValue2 > 0.0_dp))
         prevValue = tempValue1
         prevLoss = prevLoss * real((optInTimePeriod - 1), dp)
         prevGain = prevGain * real((optInTimePeriod - 1), dp)
         prevGain = prevGain + gainDelta
         prevLoss = prevLoss + (gainDelta - tempValue2)
         prevLoss = prevLoss * invPeriod
         prevGain = prevGain * invPeriod
         today = today + 1
      end do
   end if
   do while (today <= endIdx)
      tempValue1 = inReal(today)
      today = today + 1
      tempValue2 = tempValue1 - prevValue
      gainDelta = merge(tempValue2, 0.0_dp, (tempValue2 > 0.0_dp))
      prevValue = tempValue1
      prevLoss = prevLoss * real((optInTimePeriod - 1), dp)
      prevGain = prevGain * real((optInTimePeriod - 1), dp)
      prevGain = prevGain + gainDelta
      prevLoss = prevLoss + (gainDelta - tempValue2)
      prevLoss = prevLoss * invPeriod
      prevGain = prevGain * invPeriod
      tempValue1 = prevGain + prevLoss
      if (tempValue1 >= 2.2250738585072014e-308_dp) then
         outReal(outIdx) = 100.0_dp * (prevGain / tempValue1)
         outIdx = outIdx + 1
      else
         outReal(outIdx) = 50.0_dp
         outIdx = outIdx + 1
      end if
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_RSI

end module ta_func_rsi
