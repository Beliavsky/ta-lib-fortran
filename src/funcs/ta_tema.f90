!> Triple Exponential Moving Average (Overlap Studies): TA-Lib's TA_TEMA,
!> translated from its C source (src/ta_func/ta_TEMA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_tema
use ta_common
use ta_defs
use ta_func_ema
implicit none
private
public :: TA_TEMA_Lookback, TA_TEMA

contains

integer function TA_TEMA_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   integer :: retValue
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 30
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   retValue = TA_EMA_Lookback(optInTimePeriod)
   ta_ret = retValue * 3
   return
end function TA_TEMA_Lookback

integer function TA_TEMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: prevEMA1
   real(dp) :: prevEMA2
   real(dp) :: prevEMA3
   real(dp) :: tempReal
   real(dp) :: optInK_1
   real(dp) :: emaBeta
   integer :: i
   integer :: today
   integer :: outIdx
   integer :: lookbackEMA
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
   outNBElement = 0
   outBegIdx = 0
   lookbackEMA = TA_EMA_Lookback(optInTimePeriod)
   lookbackTotal = lookbackEMA * 3
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInTimePeriod == 1) then
      outBegIdx = startIdx
      outIdx = 0
      do while (startIdx <= endIdx)
         outReal(outIdx) = inReal(startIdx)
         outIdx = outIdx + 1
         startIdx = startIdx + 1
      end do
      outNBElement = outIdx
      ta_ret = TA_SUCCESS
      return
   end if
   emaBeta = real((optInTimePeriod - 1), dp) / real((optInTimePeriod + 1), dp)
   optInK_1 = 1.0_dp - emaBeta
   if (emaBeta < 0.5_dp) then
      emaBeta = 1.0_dp - optInK_1
   end if
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      prevEMA1 = inReal(0)
      today = 1
      do while (today <= (startIdx - (lookbackEMA * 2)))
         prevEMA1 = ieee_fma(emaBeta, prevEMA1, (optInK_1 * inReal(today)))
         today = today + 1
      end do
      prevEMA2 = prevEMA1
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
      prevEMA1 = tempReal / optInTimePeriod
      do while (today <= (startIdx - (lookbackEMA * 2)))
         prevEMA1 = ieee_fma(emaBeta, prevEMA1, (optInK_1 * inReal(today)))
         today = today + 1
      end do
      tempReal = 0.0_dp
      tempReal = tempReal + prevEMA1
      i = optInTimePeriod - 1
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         prevEMA1 = ieee_fma(emaBeta, prevEMA1, (optInK_1 * inReal(today)))
         today = today + 1
         tempReal = tempReal + prevEMA1
      end do
      prevEMA2 = tempReal / optInTimePeriod
   end if
   do while (today <= (startIdx - lookbackEMA))
      prevEMA1 = ieee_fma(emaBeta, prevEMA1, (optInK_1 * inReal(today)))
      today = today + 1
      prevEMA2 = ieee_fma(emaBeta, prevEMA2, (optInK_1 * prevEMA1))
   end do
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      prevEMA3 = prevEMA2
   else
      tempReal = 0.0_dp
      tempReal = tempReal + prevEMA2
      i = optInTimePeriod - 1
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         prevEMA1 = ieee_fma(emaBeta, prevEMA1, (optInK_1 * inReal(today)))
         today = today + 1
         prevEMA2 = ieee_fma(emaBeta, prevEMA2, (optInK_1 * prevEMA1))
         tempReal = tempReal + prevEMA2
      end do
      prevEMA3 = tempReal / optInTimePeriod
   end if
   do while (today <= startIdx)
      prevEMA1 = ieee_fma(emaBeta, prevEMA1, (optInK_1 * inReal(today)))
      today = today + 1
      prevEMA2 = ieee_fma(emaBeta, prevEMA2, (optInK_1 * prevEMA1))
      prevEMA3 = ieee_fma(emaBeta, prevEMA3, (optInK_1 * prevEMA2))
   end do
   outReal(0) = prevEMA3 + ((3.0_dp * prevEMA1) - (3.0_dp * prevEMA2))
   outIdx = 1
   do while (today <= endIdx)
      prevEMA1 = ieee_fma(emaBeta, prevEMA1, (optInK_1 * inReal(today)))
      today = today + 1
      prevEMA2 = ieee_fma(emaBeta, prevEMA2, (optInK_1 * prevEMA1))
      prevEMA3 = ieee_fma(emaBeta, prevEMA3, (optInK_1 * prevEMA2))
      outReal(outIdx) = prevEMA3 + ((3.0_dp * prevEMA1) - (3.0_dp * prevEMA2))
      outIdx = outIdx + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_TEMA

end module ta_func_tema
