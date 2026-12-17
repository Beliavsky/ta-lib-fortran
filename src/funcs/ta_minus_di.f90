!> Minus Directional Indicator (Momentum Indicators): TA-Lib's TA_MINUS_DI,
!> translated from its C source (src/ta_func/ta_MINUS_DI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_minus_di
use ta_common
use ta_defs
implicit none
private
public :: TA_MINUS_DI_Lookback, TA_MINUS_DI

contains

integer function TA_MINUS_DI_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInTimePeriod > 1) then
      ta_ret = optInTimePeriod + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_MINUS_DI), merge(merge((10 * optInTimePeriod), 0,  &
         (optInTimePeriod > 1)), merge((19 * optInTimePeriod), 0, (optInTimePeriod > 1)),  &
         (TA_Globals%unstablePeriod(TA_FUNC_UNST_MINUS_DI) == (100000000 + 4))),  &
         (TA_Globals%unstablePeriod(TA_FUNC_UNST_MINUS_DI) <= 100000000))
      return
   else
      ta_ret = 1
      return
   end if
end function TA_MINUS_DI_Lookback

integer function TA_MINUS_DI(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, outBegIdx, outNBElement, outReal)  &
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
   integer :: today
   integer :: lookbackTotal
   integer :: outIdx
   real(dp) :: prevHigh
   real(dp) :: prevLow
   real(dp) :: prevClose
   real(dp) :: invPeriod
   real(dp) :: prevMinusDM
   real(dp) :: prevTR
   real(dp) :: tempReal
   real(dp) :: diffP
   real(dp) :: diffM
   real(dp) :: minusDM1
   integer :: i
   real(dp) :: u_true_range_0
   real(dp) :: range_0
   real(dp) :: tmp_0
   real(dp) :: u_true_range_1
   real(dp) :: range_1
   real(dp) :: tmp_1
   real(dp) :: u_true_range_2
   real(dp) :: range_2
   real(dp) :: tmp_2
   real(dp) :: u_true_range_3
   real(dp) :: range_3
   real(dp) :: tmp_3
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
   lookbackTotal = TA_MINUS_DI_Lookback(optInTimePeriod)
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
      prevClose = inClose(today)
      do while (today < endIdx)
         today = today + 1
         tempReal = inHigh(today)
         diffP = tempReal - prevHigh
         prevHigh = tempReal
         tempReal = inLow(today)
         diffM = prevLow - tempReal
         prevLow = tempReal
         if ((diffM > 0) .and. (diffP < diffM)) then
            range_0 = prevHigh - prevLow
            tmp_0 = abs((prevHigh - prevClose))
            if (tmp_0 > range_0) then
               range_0 = tmp_0
            end if
            tmp_0 = abs((prevLow - prevClose))
            if (tmp_0 > range_0) then
               range_0 = tmp_0
            end if
            u_true_range_0 = range_0
            tempReal = u_true_range_0
            if (tempReal <= 0.0_dp) then
               outReal(outIdx) = 0.0_dp
               outIdx = outIdx + 1
            else
               outReal(outIdx) = diffM / tempReal
               outIdx = outIdx + 1
            end if
         else
            outReal(outIdx) = 0.0_dp
            outIdx = outIdx + 1
         end if
         prevClose = inClose(today)
      end do
      outNBElement = outIdx
      ta_ret = TA_SUCCESS
      return
   end if
   invPeriod = 1.0_dp / real(optInTimePeriod, dp)
   today = startIdx
   outBegIdx = today
   prevMinusDM = 0.0_dp
   prevTR = 0.0_dp
   today = startIdx - lookbackTotal
   prevHigh = inHigh(today)
   prevLow = inLow(today)
   prevClose = inClose(today)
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
      range_1 = prevHigh - prevLow
      tmp_1 = abs((prevHigh - prevClose))
      if (tmp_1 > range_1) then
         range_1 = tmp_1
      end if
      tmp_1 = abs((prevLow - prevClose))
      if (tmp_1 > range_1) then
         range_1 = tmp_1
      end if
      u_true_range_1 = range_1
      tempReal = u_true_range_1
      prevTR = prevTR + tempReal
      prevClose = inClose(today)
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
      range_2 = prevHigh - prevLow
      tmp_2 = abs((prevHigh - prevClose))
      if (tmp_2 > range_2) then
         range_2 = tmp_2
      end if
      tmp_2 = abs((prevLow - prevClose))
      if (tmp_2 > range_2) then
         range_2 = tmp_2
      end if
      u_true_range_2 = range_2
      tempReal = u_true_range_2
      prevTR = (prevTR - (prevTR * invPeriod)) + tempReal
      prevClose = inClose(today)
   end do
   if (prevTR >= 2.2250738585072014e-308_dp) then
      outReal(0) = 100.0_dp * (prevMinusDM / prevTR)
   else
      outReal(0) = 0.0_dp
   end if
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
      range_3 = prevHigh - prevLow
      tmp_3 = abs((prevHigh - prevClose))
      if (tmp_3 > range_3) then
         range_3 = tmp_3
      end if
      tmp_3 = abs((prevLow - prevClose))
      if (tmp_3 > range_3) then
         range_3 = tmp_3
      end if
      u_true_range_3 = range_3
      tempReal = u_true_range_3
      prevTR = (prevTR - (prevTR * invPeriod)) + tempReal
      prevClose = inClose(today)
      if (prevTR >= 2.2250738585072014e-308_dp) then
         outReal(outIdx) = 100.0_dp * (prevMinusDM / prevTR)
         outIdx = outIdx + 1
      else
         outReal(outIdx) = 0.0_dp
         outIdx = outIdx + 1
      end if
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MINUS_DI

end module ta_func_minus_di
