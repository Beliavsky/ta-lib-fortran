!> Klinger Volume Oscillator (Volume Indicators): TA-Lib's TA_KVO,
!> translated from its C source (src/ta_func/ta_KVO.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_kvo
use ta_common
use ta_defs
use ta_func_ema
implicit none
private
public :: TA_KVO_Lookback, TA_KVO

contains

integer function kvo_auto_offset(optInFastPeriod, optInSlowPeriod, optInSignalPeriod) result(ta_ret)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInSignalPeriod
   ta_ret = 0
   ta_ret = merge(0, merge((merge(((((((4 * 10) + 23) / 3) * merge(optInFastPeriod, merge(optInSlowPeriod, optInSignalPeriod,  &
      (optInSlowPeriod > optInSignalPeriod)), (optInFastPeriod > merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod >  &
      optInSignalPeriod))))) + 1) / 2), 0, (merge(optInFastPeriod, merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod >  &
      optInSignalPeriod)), (optInFastPeriod > merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod > optInSignalPeriod))))  &
      > 1)) - merge((((10 * merge(optInFastPeriod, merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod >  &
      optInSignalPeriod)), (optInFastPeriod > merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod > optInSignalPeriod)))))  &
      + 1) / 2), 0, (merge(optInFastPeriod, merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod > optInSignalPeriod)),  &
      (optInFastPeriod > merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod > optInSignalPeriod)))) > 1))),  &
      (merge(((((((4 * 19) + 23) / 3) * merge(optInFastPeriod, merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod >  &
      optInSignalPeriod)), (optInFastPeriod > merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod > optInSignalPeriod)))))  &
      + 1) / 2), 0, (merge(optInFastPeriod, merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod > optInSignalPeriod)),  &
      (optInFastPeriod > merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod > optInSignalPeriod)))) > 1)) - merge((((19 *  &
      merge(optInFastPeriod, merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod > optInSignalPeriod)), (optInFastPeriod >  &
      merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod > optInSignalPeriod))))) + 1) / 2), 0, (merge(optInFastPeriod,  &
      merge(optInSlowPeriod, optInSignalPeriod, (optInSlowPeriod > optInSignalPeriod)), (optInFastPeriod > merge(optInSlowPeriod,  &
      optInSignalPeriod, (optInSlowPeriod > optInSignalPeriod)))) > 1))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_EMA) ==  &
      (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_EMA) <= 100000000))
   return
end function kvo_auto_offset

integer function TA_KVO_Lookback(optInFastPeriod, optInSlowPeriod, optInSignalPeriod) result(ta_ret)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInSignalPeriod
   integer :: longestPeriod
   ta_ret = 0
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 34
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 55
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 13
   else if ((optInSignalPeriod < 2) .or. (optInSignalPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   longestPeriod = optInFastPeriod
   if (optInSlowPeriod > longestPeriod) then
      longestPeriod = optInSlowPeriod
   end if
   if (optInSignalPeriod > longestPeriod) then
      longestPeriod = optInSignalPeriod
   end if
   ta_ret = (1 + TA_EMA_Lookback(longestPeriod)) + merge(0, kvo_auto_offset(optInFastPeriod, optInSlowPeriod, optInSignalPeriod),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_EMA) <= 100000000))
   return
end function TA_KVO_Lookback

integer function TA_KVO(startIdx, endIdx, inHigh, inLow, inClose, inVolume, optInFastPeriod, optInSlowPeriod, optInSignalPeriod,  &
   outBegIdx, outNBElement, outKVO, outKVOSignal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   real(dp), intent(in) :: inVolume(0:)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInSignalPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outKVO(0:)
   real(dp), intent(inout) :: outKVOSignal(0:)
   real(dp) :: kFast
   real(dp) :: kSlow
   real(dp) :: kSignal
   real(dp) :: betaFast
   real(dp) :: betaSlow
   real(dp) :: betaSignal
   real(dp) :: hlc
   real(dp) :: prevHlc
   real(dp) :: dmToday
   real(dp) :: prevDm
   real(dp) :: emaFast
   real(dp) :: emaSlow
   real(dp) :: cm
   real(dp) :: vf
   real(dp) :: trend
   real(dp) :: prevTrend
   real(dp) :: kvoValue
   real(dp) :: signalValue
   integer :: lookbackTotal
   integer :: today
   integer :: outIdx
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
      optInFastPeriod = 34
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 55
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 13
   else if ((optInSignalPeriod < 2) .or. (optInSignalPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_KVO_Lookback(optInFastPeriod, optInSlowPeriod, optInSignalPeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   betaFast = real((optInFastPeriod - 1), dp) / real((optInFastPeriod + 1), dp)
   kFast = 1.0_dp - betaFast
   if (betaFast < 0.5_dp) then
      betaFast = 1.0_dp - kFast
   end if
   betaSlow = real((optInSlowPeriod - 1), dp) / real((optInSlowPeriod + 1), dp)
   kSlow = 1.0_dp - betaSlow
   if (betaSlow < 0.5_dp) then
      betaSlow = 1.0_dp - kSlow
   end if
   betaSignal = real((optInSignalPeriod - 1), dp) / real((optInSignalPeriod + 1), dp)
   kSignal = 1.0_dp - betaSignal
   if (betaSignal < 0.5_dp) then
      betaSignal = 1.0_dp - kSignal
   end if
   today = startIdx - lookbackTotal
   prevHlc = (inHigh(today) + inLow(today)) + inClose(today)
   prevDm = inHigh(today) - inLow(today)
   prevTrend = 1.0_dp
   today = today + 1
   hlc = (inHigh(today) + inLow(today)) + inClose(today)
   dmToday = inHigh(today) - inLow(today)
   if (hlc > prevHlc) then
      trend = 1.0_dp
   else if (hlc < prevHlc) then
      trend = -1.0_dp
   else
      trend = prevTrend
   end if
   cm = prevDm + dmToday
   if (cm == 0.0_dp) then
      vf = 0.0_dp
   else
      vf = ((inVolume(today) * abs(((2.0_dp * (dmToday / cm)) - 1.0_dp))) * 100.0_dp) * trend
   end if
   emaFast = vf
   emaSlow = vf
   kvoValue = emaFast - emaSlow
   signalValue = kvoValue
   prevHlc = hlc
   prevDm = dmToday
   prevTrend = trend
   today = today + 1
   do while (today < startIdx)
      hlc = (inHigh(today) + inLow(today)) + inClose(today)
      dmToday = inHigh(today) - inLow(today)
      if (hlc > prevHlc) then
         trend = 1.0_dp
      else if (hlc < prevHlc) then
         trend = -1.0_dp
      else
         trend = prevTrend
      end if
      if (trend /= prevTrend) then
         cm = prevDm + dmToday
      else
         cm = cm + dmToday
      end if
      if (cm == 0.0_dp) then
         vf = 0.0_dp
      else
         vf = ((inVolume(today) * abs(((2.0_dp * (dmToday / cm)) - 1.0_dp))) * 100.0_dp) * trend
      end if
      emaFast = ieee_fma(betaFast, emaFast, (kFast * vf))
      emaSlow = ieee_fma(betaSlow, emaSlow, (kSlow * vf))
      kvoValue = emaFast - emaSlow
      signalValue = ieee_fma(betaSignal, signalValue, (kSignal * kvoValue))
      prevHlc = hlc
      prevDm = dmToday
      prevTrend = trend
      today = today + 1
   end do
   outIdx = 0
   do while (today <= endIdx)
      hlc = (inHigh(today) + inLow(today)) + inClose(today)
      dmToday = inHigh(today) - inLow(today)
      if (hlc > prevHlc) then
         trend = 1.0_dp
      else if (hlc < prevHlc) then
         trend = -1.0_dp
      else
         trend = prevTrend
      end if
      if (trend /= prevTrend) then
         cm = prevDm + dmToday
      else
         cm = cm + dmToday
      end if
      if (cm == 0.0_dp) then
         vf = 0.0_dp
      else
         vf = ((inVolume(today) * abs(((2.0_dp * (dmToday / cm)) - 1.0_dp))) * 100.0_dp) * trend
      end if
      emaFast = ieee_fma(betaFast, emaFast, (kFast * vf))
      emaSlow = ieee_fma(betaSlow, emaSlow, (kSlow * vf))
      kvoValue = emaFast - emaSlow
      signalValue = ieee_fma(betaSignal, signalValue, (kSignal * kvoValue))
      outKVO(outIdx) = kvoValue
      outKVOSignal(outIdx) = signalValue
      outIdx = outIdx + 1
      prevHlc = hlc
      prevDm = dmToday
      prevTrend = trend
      today = today + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_KVO

end module ta_func_kvo
