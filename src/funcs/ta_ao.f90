!> Awesome Oscillator (Momentum Indicators): TA-Lib's TA_AO,
!> translated from its C source (src/ta_func/ta_AO.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_ao
use ta_common
use ta_defs
use ta_func_sma
implicit none
private
public :: TA_AO_Lookback, TA_AO

contains

integer function TA_AO_Lookback(optInFastPeriod, optInSlowPeriod) result(ta_ret)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   ta_ret = 0
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 5
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 34
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_SMA_Lookback(merge(optInFastPeriod, optInSlowPeriod, (optInFastPeriod > optInSlowPeriod)))
   return
end function TA_AO_Lookback

integer function TA_AO(startIdx, endIdx, inHigh, inLow, optInFastPeriod, optInSlowPeriod, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: sumFast
   real(dp) :: sumSlow
   real(dp) :: medianPrice
   real(dp) :: tempReal
   integer :: i
   integer :: outIdx
   integer :: trailingFastIdx
   integer :: trailingSlowIdx
   integer :: lookbackTotal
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
      optInFastPeriod = 5
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 34
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_AO_Lookback(optInFastPeriod, optInSlowPeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   sumFast = 0.0_dp
   sumSlow = 0.0_dp
   trailingFastIdx = startIdx - (optInFastPeriod - 1)
   trailingSlowIdx = startIdx - (optInSlowPeriod - 1)
   i = startIdx - lookbackTotal
   do while (i < startIdx)
      medianPrice = (inHigh(i) + inLow(i)) / 2.0_dp
      if (i >= trailingFastIdx) then
         sumFast = sumFast + medianPrice
      end if
      if (i >= trailingSlowIdx) then
         sumSlow = sumSlow + medianPrice
      end if
      i = i + 1
   end do
   outIdx = 0
   do while (i <= endIdx)
      medianPrice = (inHigh(i) + inLow(i)) / 2.0_dp
      sumFast = sumFast + medianPrice
      sumSlow = sumSlow + medianPrice
      i = i + 1
      tempReal = (sumFast / real(optInFastPeriod, dp)) - (sumSlow / real(optInSlowPeriod, dp))
      sumFast = sumFast - ((inHigh(trailingFastIdx) + inLow(trailingFastIdx)) / 2.0_dp)
      sumSlow = sumSlow - ((inHigh(trailingSlowIdx) + inLow(trailingSlowIdx)) / 2.0_dp)
      trailingFastIdx = trailingFastIdx + 1
      trailingSlowIdx = trailingSlowIdx + 1
      outReal(outIdx) = tempReal
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_AO

end module ta_func_ao
