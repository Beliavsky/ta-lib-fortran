!> Chaikin A/D Oscillator (Volume Indicators): TA-Lib's TA_ADOSC,
!> translated from its C source (src/ta_func/ta_ADOSC.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_adosc
use ta_common
use ta_defs
use ta_func_ema
implicit none
private
public :: TA_ADOSC_Lookback, TA_ADOSC

contains

integer function adosc_auto_offset(optInFastPeriod, optInSlowPeriod) result(ta_ret)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   ta_ret = 0
   ta_ret = merge(0, merge(((((15 * merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))) + (3 *  &
      (((((((((((((((merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 2),  &
      merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod,  &
      (optInFastPeriod > optInSlowPeriod)) / 2) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))  &
      + merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 4), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 4) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 8), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 8) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 16), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 16) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 32), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 32) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 64), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 64) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 128), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 128) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 256), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 256) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 512), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 512) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 1024), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 1024) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 2048), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 2048) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 4096), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 4096) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 8192), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 8192) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 16384), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 16384) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 32768), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 32768) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 65536), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 65536) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))))) + 7) / 8),  &
      ((((15 * merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))) + (3 *  &
      (((((((((((((((merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 2),  &
      merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod,  &
      (optInFastPeriod > optInSlowPeriod)) / 2) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))  &
      + merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 4), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 4) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 8), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 8) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 16), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 16) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 32), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 32) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 64), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 64) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 128), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 128) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 256), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 256) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 512), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 512) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 1024), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 1024) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 2048), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 2048) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 4096), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 4096) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 8192), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 8192) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 16384), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 16384) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 32768), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 32768) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))) +  &
      merge((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)) / 65536), merge(optInFastPeriod,  &
      optInSlowPeriod, (optInFastPeriod < optInSlowPeriod)), ((merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod >  &
      optInSlowPeriod)) / 65536) < merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod < optInSlowPeriod))))))) + 7) / 8),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_EMA) == (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_EMA) <=  &
      100000000))
   return
end function adosc_auto_offset

integer function TA_ADOSC_Lookback(optInFastPeriod, optInSlowPeriod) result(ta_ret)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer :: slowestPeriod
   ta_ret = 0
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 3
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 10
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInFastPeriod < optInSlowPeriod) then
      slowestPeriod = optInSlowPeriod
   else
      slowestPeriod = optInFastPeriod
   end if
   ta_ret = TA_EMA_Lookback(slowestPeriod) + merge(0, adosc_auto_offset(optInFastPeriod, optInSlowPeriod),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_EMA) <= 100000000))
   return
end function TA_ADOSC_Lookback

integer function TA_ADOSC(startIdx, endIdx, inHigh, inLow, inClose, inVolume, optInFastPeriod, optInSlowPeriod, outBegIdx,  &
   outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   real(dp), intent(in) :: inVolume(0:)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: today
   integer :: outIdx
   integer :: lookbackTotal
   real(dp) :: high
   real(dp) :: low
   real(dp) :: close
   real(dp) :: tmp
   real(dp) :: slowEMA
   real(dp) :: slowk
   real(dp) :: one_minus_slowk
   real(dp) :: fastEMA
   real(dp) :: fastk
   real(dp) :: one_minus_fastk
   real(dp) :: ad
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
      optInFastPeriod = 3
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 10
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_ADOSC_Lookback(optInFastPeriod, optInSlowPeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outBegIdx = startIdx
   today = startIdx - lookbackTotal
   ad = 0.0_dp
   one_minus_fastk = real((optInFastPeriod - 1), dp) / real((optInFastPeriod + 1), dp)
   fastk = 1.0_dp - one_minus_fastk
   if (one_minus_fastk < 0.5_dp) then
      one_minus_fastk = 1.0_dp - fastk
   end if
   one_minus_slowk = real((optInSlowPeriod - 1), dp) / real((optInSlowPeriod + 1), dp)
   slowk = 1.0_dp - one_minus_slowk
   if (one_minus_slowk < 0.5_dp) then
      one_minus_slowk = 1.0_dp - slowk
   end if
   high = inHigh(today)
   low = inLow(today)
   tmp = high - low
   close = inClose(today)
   if (tmp > 0.0_dp) then
      ad = ad + ((((close - low) - (high - close)) / tmp) * inVolume(today))
   end if
   today = today + 1
   fastEMA = ad
   slowEMA = ad
   do while (today < startIdx)
      high = inHigh(today)
      low = inLow(today)
      tmp = high - low
      close = inClose(today)
      if (tmp > 0.0_dp) then
         ad = ad + ((((close - low) - (high - close)) / tmp) * inVolume(today))
      end if
      today = today + 1
      fastEMA = ieee_fma(one_minus_fastk, fastEMA, (fastk * ad))
      slowEMA = ieee_fma(one_minus_slowk, slowEMA, (slowk * ad))
   end do
   outIdx = 0
   do while (today <= endIdx)
      high = inHigh(today)
      low = inLow(today)
      tmp = high - low
      close = inClose(today)
      if (tmp > 0.0_dp) then
         ad = ad + ((((close - low) - (high - close)) / tmp) * inVolume(today))
      end if
      today = today + 1
      fastEMA = ieee_fma(one_minus_fastk, fastEMA, (fastk * ad))
      slowEMA = ieee_fma(one_minus_slowk, slowEMA, (slowk * ad))
      outReal(outIdx) = fastEMA - slowEMA
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_ADOSC

end module ta_func_adosc
