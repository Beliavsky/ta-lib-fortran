!> Average Directional Movement Index (Momentum Indicators): TA-Lib's TA_ADX,
!> translated from its C source (src/ta_func/ta_ADX.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_adx
use ta_common
use ta_defs
implicit none
private
public :: TA_ADX_Lookback, TA_ADX

contains

integer function TA_ADX_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = ((2 * optInTimePeriod) + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_ADX), merge(((10 + 6) * optInTimePeriod), ((19  &
      + 6) * optInTimePeriod), (TA_Globals%unstablePeriod(TA_FUNC_UNST_ADX) == (100000000 + 4))),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_ADX) <= 100000000))) - 1
   return
end function TA_ADX_Lookback

integer function TA_ADX(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, outBegIdx, outNBElement, outReal)  &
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
   real(dp) :: invPeriod
   real(dp) :: prevClose
   real(dp) :: prevMinusDM
   real(dp) :: prevPlusDM
   real(dp) :: prevTR
   real(dp) :: tempReal
   real(dp) :: diffP
   real(dp) :: diffM
   real(dp) :: minusSel
   real(dp) :: plusSel
   real(dp) :: minusDM1
   real(dp) :: plusDM1
   real(dp) :: minusDI
   real(dp) :: plusDI
   real(dp) :: sumDX
   real(dp) :: prevADX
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
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_ADX_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   today = startIdx
   outBegIdx = today
   prevMinusDM = 0.0_dp
   prevPlusDM = 0.0_dp
   prevTR = 0.0_dp
   invPeriod = 1.0_dp / real(optInTimePeriod, dp)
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
      minusSel = merge(diffM, 0.0_dp, ((diffM - diffP) > 0.0_dp))
      plusSel = merge(diffP, 0.0_dp, ((diffP - diffM) > 0.0_dp))
      minusDM1 = merge(minusSel, 0.0_dp, (diffM > 0.0_dp))
      plusDM1 = merge(plusSel, 0.0_dp, (diffP > 0.0_dp))
      prevMinusDM = prevMinusDM + minusDM1
      prevPlusDM = prevPlusDM + plusDM1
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
      prevTR = prevTR + tempReal
      prevClose = inClose(today)
   end do
   sumDX = 0.0_dp
   i = optInTimePeriod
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
      prevMinusDM = prevMinusDM - (prevMinusDM * invPeriod)
      prevPlusDM = prevPlusDM - (prevPlusDM * invPeriod)
      minusSel = merge(diffM, 0.0_dp, ((diffM - diffP) > 0.0_dp))
      plusSel = merge(diffP, 0.0_dp, ((diffP - diffM) > 0.0_dp))
      minusDM1 = merge(minusSel, 0.0_dp, (diffM > 0.0_dp))
      plusDM1 = merge(plusSel, 0.0_dp, (diffP > 0.0_dp))
      prevMinusDM = prevMinusDM + minusDM1
      prevPlusDM = prevPlusDM + plusDM1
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
      prevTR = (prevTR - (prevTR * invPeriod)) + tempReal
      prevClose = inClose(today)
      if (prevTR >= 2.2250738585072014e-308_dp) then
         minusDI = 100.0_dp * (prevMinusDM / prevTR)
         plusDI = 100.0_dp * (prevPlusDM / prevTR)
         tempReal = minusDI + plusDI
         if (.not. (((-0.00000000000001_dp) < tempReal) .and. (tempReal < 0.00000000000001_dp))) then
            sumDX = sumDX + (100.0_dp * (abs((minusDI - plusDI)) / tempReal))
         end if
      end if
   end do
   prevADX = sumDX / optInTimePeriod
   i = lookbackTotal - ((2 * optInTimePeriod) - 1)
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
      prevMinusDM = prevMinusDM - (prevMinusDM * invPeriod)
      prevPlusDM = prevPlusDM - (prevPlusDM * invPeriod)
      minusSel = merge(diffM, 0.0_dp, ((diffM - diffP) > 0.0_dp))
      plusSel = merge(diffP, 0.0_dp, ((diffP - diffM) > 0.0_dp))
      minusDM1 = merge(minusSel, 0.0_dp, (diffM > 0.0_dp))
      plusDM1 = merge(plusSel, 0.0_dp, (diffP > 0.0_dp))
      prevMinusDM = prevMinusDM + minusDM1
      prevPlusDM = prevPlusDM + plusDM1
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
      if (prevTR >= 2.2250738585072014e-308_dp) then
         minusDI = 100.0_dp * (prevMinusDM / prevTR)
         plusDI = 100.0_dp * (prevPlusDM / prevTR)
         tempReal = minusDI + plusDI
         if (.not. (((-0.00000000000001_dp) < tempReal) .and. (tempReal < 0.00000000000001_dp))) then
            tempReal = 100.0_dp * (abs((minusDI - plusDI)) / tempReal)
            prevADX = prevADX - ((prevADX - tempReal) * invPeriod)
         end if
      end if
   end do
   outReal(0) = prevADX
   outIdx = 1
   do while (today < endIdx)
      today = today + 1
      tempReal = inHigh(today)
      diffP = tempReal - prevHigh
      prevHigh = tempReal
      tempReal = inLow(today)
      diffM = prevLow - tempReal
      prevLow = tempReal
      prevMinusDM = prevMinusDM - (prevMinusDM * invPeriod)
      prevPlusDM = prevPlusDM - (prevPlusDM * invPeriod)
      minusSel = merge(diffM, 0.0_dp, ((diffM - diffP) > 0.0_dp))
      plusSel = merge(diffP, 0.0_dp, ((diffP - diffM) > 0.0_dp))
      minusDM1 = merge(minusSel, 0.0_dp, (diffM > 0.0_dp))
      plusDM1 = merge(plusSel, 0.0_dp, (diffP > 0.0_dp))
      prevMinusDM = prevMinusDM + minusDM1
      prevPlusDM = prevPlusDM + plusDM1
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
         minusDI = 100.0_dp * (prevMinusDM / prevTR)
         plusDI = 100.0_dp * (prevPlusDM / prevTR)
         tempReal = minusDI + plusDI
         if (.not. (((-0.00000000000001_dp) < tempReal) .and. (tempReal < 0.00000000000001_dp))) then
            tempReal = 100.0_dp * (abs((minusDI - plusDI)) / tempReal)
            prevADX = prevADX - ((prevADX - tempReal) * invPeriod)
         end if
      end if
      outReal(outIdx) = prevADX
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_ADX

end module ta_func_adx
