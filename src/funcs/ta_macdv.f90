!> MACD-V, Volatility Normalised Momentum (Momentum Indicators): TA-Lib's TA_MACDV,
!> translated from its C source (src/ta_func/ta_MACDV.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_macdv
use ta_common
use ta_defs
use ta_func_atr
use ta_func_ema
implicit none
private
public :: TA_MACDV_Lookback, TA_MACDV

contains

integer function TA_MACDV_Lookback(optInFastPeriod, optInSlowPeriod, optInSignalPeriod) result(ta_ret)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInSignalPeriod
   integer :: tempInteger
   integer :: lookbackLine
   integer :: lookbackATR
   ta_ret = 0
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 12
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 26
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 1) .or. (optInSignalPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSlowPeriod < optInFastPeriod) then
      tempInteger = optInSlowPeriod
      optInSlowPeriod = optInFastPeriod
      optInFastPeriod = tempInteger
   end if
   lookbackLine = TA_EMA_Lookback(optInSlowPeriod)
   lookbackATR = TA_ATR_Lookback(optInSlowPeriod)
   if (lookbackATR > lookbackLine) then
      lookbackLine = lookbackATR
   end if
   ta_ret = lookbackLine + TA_EMA_Lookback(optInSignalPeriod)
   return
end function TA_MACDV_Lookback

integer function TA_MACDV(startIdx, endIdx, inHigh, inLow, inClose, optInFastPeriod, optInSlowPeriod, optInSignalPeriod,  &
   outBegIdx, outNBElement, outMACDV, outMACDVSignal, outMACDVHist) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInSignalPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outMACDV(0:)
   real(dp), intent(inout) :: outMACDVSignal(0:)
   real(dp), intent(inout) :: outMACDVHist(0:)
   real(dp) :: prevFast
   real(dp) :: prevSlow
   real(dp) :: prevATR
   real(dp) :: prevSignal
   real(dp) :: lineValue
   real(dp) :: tempReal
   real(dp) :: slowK
   real(dp) :: fastK
   real(dp) :: signalK
   real(dp) :: slowBeta
   real(dp) :: fastBeta
   real(dp) :: signalBeta
   real(dp) :: wAlpha
   real(dp) :: wBeta
   real(dp) :: periodTotal
   real(dp) :: val2
   real(dp) :: val3
   real(dp) :: greatest
   real(dp) :: spread
   real(dp) :: bandScale
   real(dp) :: periodScale
   real(dp) :: tempCY
   real(dp) :: tempLT
   real(dp) :: tempHT
   integer :: i
   integer :: today
   integer :: outIdx
   integer :: tempInteger
   integer :: lookbackTotal
   integer :: lookbackSignal
   integer :: lookbackSlow
   integer :: lookbackFast
   integer :: lookbackATR
   integer :: lineIdx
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
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 12
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 26
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 1) .or. (optInSignalPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowPeriod < optInFastPeriod) then
      tempInteger = optInSlowPeriod
      optInSlowPeriod = optInFastPeriod
      optInFastPeriod = tempInteger
   end if
   slowBeta = real((optInSlowPeriod - 1), dp) / real((optInSlowPeriod + 1), dp)
   slowK = 1.0_dp - slowBeta
   if (slowBeta < 0.5_dp) then
      slowBeta = 1.0_dp - slowK
   end if
   fastBeta = real((optInFastPeriod - 1), dp) / real((optInFastPeriod + 1), dp)
   fastK = 1.0_dp - fastBeta
   if (fastBeta < 0.5_dp) then
      fastBeta = 1.0_dp - fastK
   end if
   signalBeta = real((optInSignalPeriod - 1), dp) / real((optInSignalPeriod + 1), dp)
   signalK = 1.0_dp - signalBeta
   if (signalBeta < 0.5_dp) then
      signalBeta = 1.0_dp - signalK
   end if
   wBeta = real((optInSlowPeriod - 1), dp) / real(optInSlowPeriod, dp)
   wAlpha = 1.0_dp - wBeta
   periodScale = real((optInSlowPeriod + 1), dp)
   lookbackSignal = TA_EMA_Lookback(optInSignalPeriod)
   lookbackSlow = TA_EMA_Lookback(optInSlowPeriod)
   lookbackFast = TA_EMA_Lookback(optInFastPeriod)
   lookbackATR = TA_ATR_Lookback(optInSlowPeriod)
   lookbackTotal = TA_MACDV_Lookback(optInFastPeriod, optInSlowPeriod, optInSignalPeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   lineIdx = startIdx - lookbackSignal
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      prevSlow = inClose(0)
      prevFast = inClose(0)
      today = 1
      do while (today <= lineIdx)
         tempReal = inClose(today)
         today = today + 1
         prevFast = ieee_fma(fastBeta, prevFast, (fastK * tempReal))
         prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
      end do
   else
      today = lineIdx - lookbackSlow
      tempReal = 0.0_dp
      i = optInSlowPeriod
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         tempReal = tempReal + inClose(today)
         today = today + 1
      end do
      prevSlow = tempReal / optInSlowPeriod
      do while (today <= lineIdx)
         tempReal = inClose(today)
         today = today + 1
         prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
      end do
      today = lineIdx - lookbackFast
      tempReal = 0.0_dp
      i = optInFastPeriod
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         tempReal = tempReal + inClose(today)
         today = today + 1
      end do
      prevFast = tempReal / optInFastPeriod
      do while (today <= lineIdx)
         tempReal = inClose(today)
         today = today + 1
         prevFast = ieee_fma(fastBeta, prevFast, (fastK * tempReal))
      end do
   end if
   today = (lineIdx - lookbackATR) + 1
   periodTotal = 0.0_dp
   i = optInSlowPeriod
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
   prevATR = periodTotal / optInSlowPeriod
   do while (today <= lineIdx)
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
   end do
   spread = prevFast - prevSlow
   bandScale = abs(prevFast)
   if (abs(prevSlow) > bandScale) then
      bandScale = abs(prevSlow)
   end if
   bandScale = bandScale * periodScale
   lineValue = 0.0_dp
   if (((.not. (abs(spread) <= (0.00000000000001_dp * bandScale))) .and. (.not. (abs(prevATR) <= (0.00000000000001_dp *  &
      bandScale)))) .and. (prevATR >= 2.2250738585072014e-308_dp)) then
      lineValue = (spread / prevATR) * 100.0_dp
   end if
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      prevSignal = lineValue
   else
      prevSignal = 0.0_dp
      prevSignal = prevSignal + lineValue
      i = optInSignalPeriod - 1
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         tempLT = inLow(today)
         tempHT = inHigh(today)
         tempCY = inClose((today - 1))
         tempReal = inClose(today)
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
         prevFast = ieee_fma(fastBeta, prevFast, (fastK * tempReal))
         prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
         spread = prevFast - prevSlow
         bandScale = abs(prevFast)
         if (abs(prevSlow) > bandScale) then
            bandScale = abs(prevSlow)
         end if
         bandScale = bandScale * periodScale
         lineValue = 0.0_dp
         if (((.not. (abs(spread) <= (0.00000000000001_dp * bandScale))) .and. (.not. (abs(prevATR) <= (0.00000000000001_dp *  &
            bandScale)))) .and. (prevATR >= 2.2250738585072014e-308_dp)) then
            lineValue = (spread / prevATR) * 100.0_dp
         end if
         prevSignal = prevSignal + lineValue
         today = today + 1
      end do
      prevSignal = prevSignal / optInSignalPeriod
   end if
   do while (today <= startIdx)
      tempLT = inLow(today)
      tempHT = inHigh(today)
      tempCY = inClose((today - 1))
      tempReal = inClose(today)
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
      prevFast = ieee_fma(fastBeta, prevFast, (fastK * tempReal))
      prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
      spread = prevFast - prevSlow
      bandScale = abs(prevFast)
      if (abs(prevSlow) > bandScale) then
         bandScale = abs(prevSlow)
      end if
      bandScale = bandScale * periodScale
      lineValue = 0.0_dp
      if (((.not. (abs(spread) <= (0.00000000000001_dp * bandScale))) .and. (.not. (abs(prevATR) <= (0.00000000000001_dp *  &
         bandScale)))) .and. (prevATR >= 2.2250738585072014e-308_dp)) then
         lineValue = (spread / prevATR) * 100.0_dp
      end if
      if (optInSignalPeriod == 1) then
         prevSignal = lineValue
      else
         prevSignal = ieee_fma(signalBeta, prevSignal, (signalK * lineValue))
      end if
      today = today + 1
   end do
   outMACDV(0) = lineValue
   outMACDVSignal(0) = prevSignal
   outMACDVHist(0) = lineValue - prevSignal
   outIdx = 1
   do while (today <= endIdx)
      tempLT = inLow(today)
      tempHT = inHigh(today)
      tempCY = inClose((today - 1))
      tempReal = inClose(today)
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
      prevFast = ieee_fma(fastBeta, prevFast, (fastK * tempReal))
      prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
      spread = prevFast - prevSlow
      bandScale = abs(prevFast)
      if (abs(prevSlow) > bandScale) then
         bandScale = abs(prevSlow)
      end if
      bandScale = bandScale * periodScale
      lineValue = 0.0_dp
      if (((.not. (abs(spread) <= (0.00000000000001_dp * bandScale))) .and. (.not. (abs(prevATR) <= (0.00000000000001_dp *  &
         bandScale)))) .and. (prevATR >= 2.2250738585072014e-308_dp)) then
         lineValue = (spread / prevATR) * 100.0_dp
      end if
      if (optInSignalPeriod == 1) then
         prevSignal = lineValue
      else
         prevSignal = ieee_fma(signalBeta, prevSignal, (signalK * lineValue))
      end if
      outMACDV(outIdx) = lineValue
      outMACDVSignal(outIdx) = prevSignal
      outMACDVHist(outIdx) = lineValue - prevSignal
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MACDV

end module ta_func_macdv
