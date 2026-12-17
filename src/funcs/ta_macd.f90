!> Moving Average Convergence/Divergence (Momentum Indicators): TA-Lib's TA_MACD,
!> translated from its C source (src/ta_func/ta_MACD.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_macd
use ta_common
use ta_defs
use ta_func_ema
implicit none
private
public :: TA_MACD_Lookback, TA_MACD

contains

integer function TA_MACD_Lookback(optInFastPeriod, optInSlowPeriod, optInSignalPeriod) result(ta_ret)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInSignalPeriod
   integer :: tempInteger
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
   ta_ret = TA_EMA_Lookback(optInSlowPeriod) + TA_EMA_Lookback(optInSignalPeriod)
   return
end function TA_MACD_Lookback

integer function TA_MACD(startIdx, endIdx, inReal, optInFastPeriod, optInSlowPeriod, optInSignalPeriod, outBegIdx, outNBElement,  &
   outMACD, outMACDSignal, outMACDHist) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInSignalPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outMACD(0:)
   real(dp), intent(inout) :: outMACDSignal(0:)
   real(dp), intent(inout) :: outMACDHist(0:)
   real(dp) :: prevFast
   real(dp) :: prevSlow
   real(dp) :: prevSignal
   real(dp) :: macdValue
   real(dp) :: tempReal
   real(dp) :: slowK
   real(dp) :: fastK
   real(dp) :: signalK
   real(dp) :: slowBeta
   real(dp) :: fastBeta
   real(dp) :: signalBeta
   integer :: i
   integer :: today
   integer :: outIdx
   integer :: tempInteger
   integer :: lookbackTotal
   integer :: lookbackSignal
   integer :: lookbackSlow
   integer :: fastToday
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
   if (optInSlowPeriod == 0) then
      optInSlowPeriod = 26
      slowBeta = 1.0_dp - 0.075_dp
   else
      slowBeta = real((optInSlowPeriod - 1), dp) / real((optInSlowPeriod + 1), dp)
   end if
   slowK = 1.0_dp - slowBeta
   if (slowBeta < 0.5_dp) then
      slowBeta = 1.0_dp - slowK
   end if
   if (optInFastPeriod == 0) then
      optInFastPeriod = 12
      fastBeta = 1.0_dp - 0.15_dp
   else
      fastBeta = real((optInFastPeriod - 1), dp) / real((optInFastPeriod + 1), dp)
   end if
   fastK = 1.0_dp - fastBeta
   if (fastBeta < 0.5_dp) then
      fastBeta = 1.0_dp - fastK
   end if
   signalBeta = real((optInSignalPeriod - 1), dp) / real((optInSignalPeriod + 1), dp)
   signalK = 1.0_dp - signalBeta
   if (signalBeta < 0.5_dp) then
      signalBeta = 1.0_dp - signalK
   end if
   lookbackSignal = TA_EMA_Lookback(optInSignalPeriod)
   lookbackSlow = TA_EMA_Lookback(optInSlowPeriod)
   lookbackTotal = lookbackSignal + lookbackSlow
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      prevFast = inReal(0)
      prevSlow = inReal(0)
      today = 1
      do while (today <= (startIdx - lookbackSignal))
         tempReal = inReal(today)
         today = today + 1
         prevFast = ieee_fma(fastBeta, prevFast, (fastK * tempReal))
         prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
      end do
      macdValue = prevFast - prevSlow
      prevSignal = macdValue
   else
      today = startIdx - lookbackTotal
      tempReal = 0.0_dp
      i = optInSlowPeriod
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         tempReal = tempReal + inReal(today)
         today = today + 1
      end do
      prevSlow = tempReal / optInSlowPeriod
      fastToday = (startIdx - lookbackTotal) + (lookbackSlow - TA_EMA_Lookback(optInFastPeriod))
      prevFast = 0.0_dp
      i = optInFastPeriod
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         prevFast = prevFast + inReal(fastToday)
         fastToday = fastToday + 1
      end do
      prevFast = prevFast / optInFastPeriod
      do while (today < fastToday)
         tempReal = inReal(today)
         today = today + 1
         prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
      end do
      do while (today <= (startIdx - lookbackSignal))
         tempReal = inReal(today)
         today = today + 1
         prevFast = ieee_fma(fastBeta, prevFast, (fastK * tempReal))
         prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
      end do
      macdValue = prevFast - prevSlow
      prevSignal = 0.0_dp
      prevSignal = prevSignal + macdValue
      i = optInSignalPeriod - 1
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         tempReal = inReal(today)
         today = today + 1
         prevFast = ieee_fma(fastBeta, prevFast, (fastK * tempReal))
         prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
         macdValue = prevFast - prevSlow
         prevSignal = prevSignal + macdValue
      end do
      prevSignal = prevSignal / optInSignalPeriod
   end if
   do while (today <= startIdx)
      tempReal = inReal(today)
      today = today + 1
      prevFast = ieee_fma(fastBeta, prevFast, (fastK * tempReal))
      prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
      macdValue = prevFast - prevSlow
      if (optInSignalPeriod == 1) then
         prevSignal = macdValue
      else
         prevSignal = ieee_fma(signalBeta, prevSignal, (signalK * macdValue))
      end if
   end do
   outMACD(0) = macdValue
   outMACDSignal(0) = prevSignal
   outMACDHist(0) = macdValue - prevSignal
   outIdx = 1
   do while (today <= endIdx)
      tempReal = inReal(today)
      today = today + 1
      prevFast = ieee_fma(fastBeta, prevFast, (fastK * tempReal))
      prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
      macdValue = prevFast - prevSlow
      if (optInSignalPeriod == 1) then
         prevSignal = macdValue
      else
         prevSignal = ieee_fma(signalBeta, prevSignal, (signalK * macdValue))
      end if
      outMACD(outIdx) = macdValue
      outMACDSignal(outIdx) = prevSignal
      outMACDHist(outIdx) = macdValue - prevSignal
      outIdx = outIdx + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MACD

end module ta_func_macd
