!> Exponential Moving Average (Overlap Studies): TA-Lib's TA_EMA,
!> translated from its C source (src/ta_func/ta_EMA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_ema
use ta_common
use ta_defs
implicit none
private
public :: TA_EMA_Lookback, TA_EMA

contains

integer function TA_EMA_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 30
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = (optInTimePeriod - 1) + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_EMA), merge(merge((((10 * optInTimePeriod) + 1)  &
      / 2), 0, (optInTimePeriod > 1)), merge((((19 * optInTimePeriod) + 1) / 2), 0, (optInTimePeriod > 1)),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_EMA) == (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_EMA) <=  &
      100000000))
   return
end function TA_EMA_Lookback

integer function TA_EMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: emaBeta
   real(dp) :: optInK_1
   real(dp) :: tempReal
   real(dp) :: prevMA
   integer :: i
   integer :: today
   integer :: outIdx
   integer :: lookbackTotal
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
      optInTimePeriod = 30
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_EMA_Lookback(optInTimePeriod)
   emaBeta = real((optInTimePeriod - 1), dp) / real((optInTimePeriod + 1), dp)
   optInK_1 = 1.0_dp - emaBeta
   if (emaBeta < 0.5_dp) then
      emaBeta = 1.0_dp - optInK_1
   end if
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInTimePeriod == 1) then
      outBegIdx = startIdx
      outIdx = 0
      today = startIdx
      do while (today <= endIdx)
         outReal(outIdx) = inReal(today)
         outIdx = outIdx + 1
         today = today + 1
      end do
      outNBElement = outIdx
      ta_ret = TA_SUCCESS
      return
   end if
   outBegIdx = startIdx
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      prevMA = inReal(0)
      today = 1
   else
      today = startIdx - lookbackTotal
      i = optInTimePeriod
      tempReal = 0.0_dp
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         tempReal = tempReal + inReal(today)
         today = today + 1
      end do
      prevMA = tempReal / optInTimePeriod
   end if
   do while (today <= startIdx)
      prevMA = ieee_fma(emaBeta, prevMA, (optInK_1 * inReal(today)))
      today = today + 1
   end do
   outReal(0) = prevMA
   outIdx = 1
   do while (today <= endIdx)
      prevMA = ieee_fma(emaBeta, prevMA, (optInK_1 * inReal(today)))
      today = today + 1
      outReal(outIdx) = prevMA
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_EMA

end module ta_func_ema
