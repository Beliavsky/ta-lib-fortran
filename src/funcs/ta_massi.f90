!> Mass Index (Volatility Indicators): TA-Lib's TA_MASSI,
!> translated from its C source (src/ta_func/ta_MASSI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_massi
use ta_common
use ta_defs
use ta_func_ema
implicit none
private
public :: TA_MASSI_Lookback, TA_MASSI

contains

integer function TA_MASSI_Lookback(optInFastPeriod, optInSlowPeriod) result(ta_ret)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   ta_ret = 0
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 9
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 25
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = (TA_EMA_Lookback(optInFastPeriod) * 2) + (optInSlowPeriod - 1)
   return
end function TA_MASSI_Lookback

integer function TA_MASSI(startIdx, endIdx, inHigh, inLow, optInFastPeriod, optInSlowPeriod, outBegIdx, outNBElement, outReal)  &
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
   real(dp) :: optInK_1
   real(dp) :: emaBeta
   real(dp) :: hl
   real(dp) :: ema1
   real(dp) :: ema2
   real(dp) :: sum1
   real(dp) :: sum2
   real(dp) :: ratio
   real(dp) :: total
   real(dp) :: tempReal
   integer :: lookbackTotal
   integer :: lookbackEma
   integer :: lookbackEma2
   integer :: today
   integer :: outIdx
   integer :: nBar
   integer :: n2
   real(dp) :: local_ratioRing(0:32 - 1)
   real(dp), allocatable :: ratioRing(:)
   integer :: ratioRing_Idx
   integer :: maxIdx_ratioRing
   ta_ret = 0
   if (allocated(ratioRing)) deallocate (ratioRing)
   allocate (ratioRing(0:(32) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 9
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 25
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackEma = TA_EMA_Lookback(optInFastPeriod)
   lookbackEma2 = lookbackEma * 2
   lookbackTotal = lookbackEma2 + (optInSlowPeriod - 1)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInSlowPeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 418
      return
   end if
   if (optInSlowPeriod > ((32))) then
      if (allocated(ratioRing)) deallocate (ratioRing)
      allocate (ratioRing(0:optInSlowPeriod - 1))
      if (.not. allocated(ratioRing)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(ratioRing)) deallocate (ratioRing)
      allocate (ratioRing(0:(32) - 1))
   end if
   maxIdx_ratioRing = optInSlowPeriod - 1
   ratioRing_Idx = 0
   outBegIdx = startIdx
   emaBeta = real((optInFastPeriod - 1), dp) / real((optInFastPeriod + 1), dp)
   optInK_1 = 1.0_dp - emaBeta
   if (emaBeta < 0.5_dp) then
      emaBeta = 1.0_dp - optInK_1
   end if
   ema1 = 0.0_dp
   ema2 = 0.0_dp
   sum1 = 0.0_dp
   sum2 = 0.0_dp
   total = 0.0_dp
   tempReal = 0.0_dp
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      today = 0
      do while (today <= startIdx)
         hl = inHigh(today) - inLow(today)
         if (today == 0) then
            ema1 = hl
         else
            ema1 = ieee_fma(emaBeta, ema1, (optInK_1 * hl))
         end if
         if (today >= ((startIdx - lookbackTotal) + lookbackEma)) then
            if (today == ((startIdx - lookbackTotal) + lookbackEma)) then
               ema2 = ema1
            else
               ema2 = ieee_fma(emaBeta, ema2, (optInK_1 * ema1))
            end if
         end if
         if (today >= ((startIdx - lookbackTotal) + lookbackEma2)) then
            if (abs(ema2) < 2.2250738585072014e-308_dp) then
               ratio = 1.0_dp
            else
               ratio = ema1 / ema2
            end if
            ratioRing(ratioRing_Idx) = ratio
            total = total + ratio
            ratioRing_Idx = ratioRing_Idx + 1
            if (ratioRing_Idx > maxIdx_ratioRing) then
               ratioRing_Idx = 0
            end if
            if (today == startIdx) then
               tempReal = total
               total = total - ratioRing(ratioRing_Idx)
            end if
         end if
         today = today + 1
      end do
   else
      today = startIdx - lookbackTotal
      nBar = 0
      do while (today <= startIdx)
         hl = inHigh(today) - inLow(today)
         if (nBar < optInFastPeriod) then
            sum1 = sum1 + hl
            if (nBar == (optInFastPeriod - 1)) then
               ema1 = sum1 / optInFastPeriod
            end if
         else
            ema1 = ieee_fma(emaBeta, ema1, (optInK_1 * hl))
         end if
         if (nBar >= lookbackEma) then
            n2 = nBar - lookbackEma
            if (n2 < optInFastPeriod) then
               sum2 = sum2 + ema1
               if (n2 == (optInFastPeriod - 1)) then
                  ema2 = sum2 / optInFastPeriod
               end if
            else
               ema2 = ieee_fma(emaBeta, ema2, (optInK_1 * ema1))
            end if
         end if
         if (nBar >= lookbackEma2) then
            if (abs(ema2) < 2.2250738585072014e-308_dp) then
               ratio = 1.0_dp
            else
               ratio = ema1 / ema2
            end if
            ratioRing(ratioRing_Idx) = ratio
            total = total + ratio
            ratioRing_Idx = ratioRing_Idx + 1
            if (ratioRing_Idx > maxIdx_ratioRing) then
               ratioRing_Idx = 0
            end if
            if (nBar == lookbackTotal) then
               tempReal = total
               total = total - ratioRing(ratioRing_Idx)
            end if
         end if
         nBar = nBar + 1
         today = today + 1
      end do
   end if
   outReal(0) = tempReal
   outIdx = 1
   do while (today <= endIdx)
      hl = inHigh(today) - inLow(today)
      ema1 = ieee_fma(emaBeta, ema1, (optInK_1 * hl))
      ema2 = ieee_fma(emaBeta, ema2, (optInK_1 * ema1))
      if (abs(ema2) < 2.2250738585072014e-308_dp) then
         ratio = 1.0_dp
      else
         ratio = ema1 / ema2
      end if
      ratioRing(ratioRing_Idx) = ratio
      total = total + ratio
      ratioRing_Idx = ratioRing_Idx + 1
      if (ratioRing_Idx > maxIdx_ratioRing) then
         ratioRing_Idx = 0
      end if
      tempReal = total
      total = total - ratioRing(ratioRing_Idx)
      outReal(outIdx) = tempReal
      outIdx = outIdx + 1
      today = today + 1
   end do
   outNBElement = outIdx
   if (allocated(ratioRing)) then
      if (allocated(ratioRing)) deallocate (ratioRing)
      if (allocated(ratioRing)) deallocate (ratioRing)
      allocate (ratioRing(0:(32) - 1))
   end if
   ta_ret = TA_SUCCESS
   return
end function TA_MASSI

end module ta_func_massi
