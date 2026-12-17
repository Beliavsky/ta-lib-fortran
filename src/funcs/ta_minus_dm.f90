!> Minus Directional Movement (Momentum Indicators): TA-Lib's TA_MINUS_DM,
!> translated from its C source (src/ta_func/ta_MINUS_DM.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_minus_dm
use ta_common
use ta_defs
implicit none
private
public :: TA_MINUS_DM_Lookback, TA_MINUS_DM

contains

integer function TA_MINUS_DM_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInTimePeriod > 1) then
      ta_ret = (optInTimePeriod + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_MINUS_DM), merge(merge((((10 * ((2 *  &
         optInTimePeriod) - 1)) + 1) / 2), 0, (optInTimePeriod > 1)), merge((((19 * ((2 * optInTimePeriod) - 1)) + 1) / 2), 0,  &
         (optInTimePeriod > 1)), (TA_Globals%unstablePeriod(TA_FUNC_UNST_MINUS_DM) == (100000000 + 4))),  &
         (TA_Globals%unstablePeriod(TA_FUNC_UNST_MINUS_DM) <= 100000000))) - 1
      return
   else
      ta_ret = 1
      return
   end if
end function TA_MINUS_DM_Lookback

integer function TA_MINUS_DM(startIdx, endIdx, inHigh, inLow, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: today
   integer :: lookbackTotal
   integer :: outIdx
   real(dp) :: prevHigh
   real(dp) :: prevLow
   real(dp) :: tempReal
   real(dp) :: invPeriod
   real(dp) :: prevMinusDM
   real(dp) :: diffP
   real(dp) :: diffM
   real(dp) :: minusDM1
   integer :: i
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
   lookbackTotal = TA_MINUS_DM_Lookback(optInTimePeriod)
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
   if (optInTimePeriod <= 1) then
      outBegIdx = startIdx
      today = startIdx - 1
      prevHigh = inHigh(today)
      prevLow = inLow(today)
      do while (today < endIdx)
         today = today + 1
         tempReal = inHigh(today)
         diffP = tempReal - prevHigh
         prevHigh = tempReal
         tempReal = inLow(today)
         diffM = prevLow - tempReal
         prevLow = tempReal
         minusDM1 = merge(diffM, 0.0_dp, (diffM > 0.0_dp))
         minusDM1 = merge(minusDM1, 0.0_dp, (diffP < diffM))
         outReal(outIdx) = minusDM1
         outIdx = outIdx + 1
      end do
      outNBElement = outIdx
      ta_ret = TA_SUCCESS
      return
   end if
   invPeriod = 1.0_dp / real(optInTimePeriod, dp)
   outBegIdx = startIdx
   prevMinusDM = 0.0_dp
   today = startIdx - lookbackTotal
   prevHigh = inHigh(today)
   prevLow = inLow(today)
   i = optInTimePeriod - 1
   do
      ta_cond = i > 0
      i = i - 1
      if (.not. ta_cond) exit
      today = today + 1
      tempReal = inHigh(today)
      diffP = tempReal - prevHigh
      prevHigh = tempReal
      tempReal = inLow(today)
      diffM = prevLow - tempReal
      prevLow = tempReal
      tempReal = diffM - diffP
      minusDM1 = merge(diffM, 0.0_dp, (tempReal > 0.0_dp))
      tempReal = prevMinusDM + minusDM1
      prevMinusDM = merge(prevMinusDM, tempReal, (prevMinusDM > tempReal))
   end do
   i = lookbackTotal - (optInTimePeriod - 1)
   do
      ta_cond = i /= 0
      i = i - 1
      if (.not. ta_cond) exit
      today = today + 1
      tempReal = inHigh(today)
      diffP = tempReal - prevHigh
      prevHigh = tempReal
      tempReal = inLow(today)
      diffM = prevLow - tempReal
      prevLow = tempReal
      tempReal = diffM - diffP
      minusDM1 = merge(diffM, 0.0_dp, (tempReal > 0.0_dp))
      tempReal = prevMinusDM - (prevMinusDM * invPeriod)
      prevMinusDM = tempReal + minusDM1
      prevMinusDM = merge(tempReal, prevMinusDM, (tempReal > prevMinusDM))
   end do
   outReal(0) = prevMinusDM
   outIdx = 1
   do while (today < endIdx)
      today = today + 1
      tempReal = inHigh(today)
      diffP = tempReal - prevHigh
      prevHigh = tempReal
      tempReal = inLow(today)
      diffM = prevLow - tempReal
      prevLow = tempReal
      tempReal = diffM - diffP
      minusDM1 = merge(diffM, 0.0_dp, (tempReal > 0.0_dp))
      tempReal = prevMinusDM - (prevMinusDM * invPeriod)
      prevMinusDM = tempReal + minusDM1
      prevMinusDM = merge(tempReal, prevMinusDM, (tempReal > prevMinusDM))
      outReal(outIdx) = prevMinusDM
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MINUS_DM

end module ta_func_minus_dm
