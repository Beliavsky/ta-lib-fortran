!> Chaikin's Volatility (Volatility Indicators): TA-Lib's TA_CVI,
!> translated from its C source (src/ta_func/ta_CVI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cvi
use ta_common
use ta_defs
use ta_func_ema
use ta_func_rocp
implicit none
private
public :: TA_CVI_Lookback, TA_CVI

contains

integer function TA_CVI_Lookback(optInTimePeriod, optInROCPeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   integer, value :: optInROCPeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInROCPeriod == TA_INTEGER_DEFAULT) then
      optInROCPeriod = 10
   else if ((optInROCPeriod < 1) .or. (optInROCPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_EMA_Lookback(optInTimePeriod) + TA_ROCP_Lookback(optInROCPeriod)
   return
end function TA_CVI_Lookback

integer function TA_CVI(startIdx, endIdx, inHigh, inLow, optInTimePeriod, optInROCPeriod, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   integer, value :: optInTimePeriod
   integer, value :: optInROCPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: prevEMA
   real(dp) :: laggedEMA
   real(dp) :: tempReal
   real(dp) :: optInK_1
   real(dp) :: emaBeta
   integer :: i
   integer :: today
   integer :: outIdx
   integer :: lookbackTotal
   real(dp) :: local_emaRing(0:32 - 1)
   real(dp), allocatable :: emaRing(:)
   integer :: emaRing_Idx
   integer :: maxIdx_emaRing
   logical :: ta_cond
   ta_ret = 0
   if (allocated(emaRing)) deallocate (emaRing)
   allocate (emaRing(0:(32) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInROCPeriod == TA_INTEGER_DEFAULT) then
      optInROCPeriod = 10
   else if ((optInROCPeriod < 1) .or. (optInROCPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_EMA_Lookback(optInTimePeriod) + TA_ROCP_Lookback(optInROCPeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInROCPeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 416
      return
   end if
   if (optInROCPeriod > ((32))) then
      if (allocated(emaRing)) deallocate (emaRing)
      allocate (emaRing(0:optInROCPeriod - 1))
      if (.not. allocated(emaRing)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(emaRing)) deallocate (emaRing)
      allocate (emaRing(0:(32) - 1))
   end if
   maxIdx_emaRing = optInROCPeriod - 1
   emaRing_Idx = 0
   emaBeta = real((optInTimePeriod - 1), dp) / real((optInTimePeriod + 1), dp)
   optInK_1 = 1.0_dp - emaBeta
   if (emaBeta < 0.5_dp) then
      emaBeta = 1.0_dp - optInK_1
   end if
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      prevEMA = inHigh(0) - inLow(0)
      today = 1
   else
      today = startIdx - lookbackTotal
      i = optInTimePeriod
      tempReal = 0.0_dp
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         tempReal = tempReal + (inHigh(today) - inLow(today))
         today = today + 1
      end do
      prevEMA = tempReal / optInTimePeriod
   end if
   emaRing(emaRing_Idx) = prevEMA
   emaRing_Idx = emaRing_Idx + 1
   if (emaRing_Idx > maxIdx_emaRing) then
      emaRing_Idx = 0
   end if
   do while (today < startIdx)
      tempReal = inHigh(today) - inLow(today)
      prevEMA = ieee_fma(emaBeta, prevEMA, (optInK_1 * tempReal))
      today = today + 1
      emaRing(emaRing_Idx) = prevEMA
      emaRing_Idx = emaRing_Idx + 1
      if (emaRing_Idx > maxIdx_emaRing) then
         emaRing_Idx = 0
      end if
   end do
   outIdx = 0
   do while (today <= endIdx)
      tempReal = inHigh(today) - inLow(today)
      prevEMA = ieee_fma(emaBeta, prevEMA, (optInK_1 * tempReal))
      today = today + 1
      laggedEMA = emaRing(emaRing_Idx)
      emaRing(emaRing_Idx) = prevEMA
      emaRing_Idx = emaRing_Idx + 1
      if (emaRing_Idx > maxIdx_emaRing) then
         emaRing_Idx = 0
      end if
      if (.not. (abs(laggedEMA) < 2.2250738585072014e-308_dp)) then
         outReal(outIdx) = 100.0_dp * ((prevEMA - laggedEMA) / laggedEMA)
         outIdx = outIdx + 1
      else
         outReal(outIdx) = 0.0_dp
         outIdx = outIdx + 1
      end if
   end do
   if (allocated(emaRing)) then
      if (allocated(emaRing)) deallocate (emaRing)
      if (allocated(emaRing)) deallocate (emaRing)
      allocate (emaRing(0:(32) - 1))
   end if
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CVI

end module ta_func_cvi
