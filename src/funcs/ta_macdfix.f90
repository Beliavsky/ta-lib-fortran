!> Moving Average Convergence/Divergence Fix 12/26 (Momentum Indicators): TA-Lib's TA_MACDFIX,
!> translated from its C source (src/ta_func/ta_MACDFIX.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_macdfix
use ta_common
use ta_defs
use ta_func_ema
implicit none
private
public :: TA_MACDFIX_Lookback, TA_MACDFIX

contains

integer function TA_MACDFIX_Lookback(optInSignalPeriod) result(ta_ret)
   integer, value :: optInSignalPeriod
   ta_ret = 0
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 1) .or. (optInSignalPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_EMA_Lookback(26) + TA_EMA_Lookback(optInSignalPeriod)
   return
end function TA_MACDFIX_Lookback

integer function TA_MACDFIX(startIdx, endIdx, inReal, optInSignalPeriod, outBegIdx, outNBElement, outMACD, outMACDSignal,  &
   outMACDHist) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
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
   integer :: lookbackTotal
   integer :: lookbackSignal
   integer :: optInFastPeriod
   integer :: optInSlowPeriod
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
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 1) .or. (optInSignalPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   optInFastPeriod = 12
   optInSlowPeriod = 26
   fastK = 0.15_dp
   fastBeta = 1.0_dp - fastK
   fastK = 1.0_dp - fastBeta
   slowK = 0.075_dp
   slowBeta = 1.0_dp - slowK
   slowK = 1.0_dp - slowBeta
   signalBeta = real((optInSignalPeriod - 1), dp) / real((optInSignalPeriod + 1), dp)
   signalK = 1.0_dp - signalBeta
   if (signalBeta < 0.5_dp) then
      signalBeta = 1.0_dp - signalK
   end if
   lookbackSignal = TA_EMA_Lookback(optInSignalPeriod)
   lookbackTotal = lookbackSignal
   lookbackTotal = lookbackTotal + TA_EMA_Lookback(26)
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
      i = optInSlowPeriod - optInFastPeriod
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         tempReal = tempReal + inReal(today)
         today = today + 1
      end do
      prevFast = 0.0_dp
      i = optInFastPeriod
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         prevFast = prevFast + inReal(today)
         tempReal = tempReal + inReal(today)
         today = today + 1
      end do
      prevSlow = tempReal / optInSlowPeriod
      prevFast = prevFast / optInFastPeriod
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
end function TA_MACDFIX

end module ta_func_macdfix
