!> Keltner Channels (Overlap Studies): TA-Lib's TA_KC,
!> translated from its C source (src/ta_func/ta_KC.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_kc
use ta_common
use ta_defs
use ta_func_atr
use ta_func_ema
use ta_func_typprice
implicit none
private
public :: TA_KC_Lookback, TA_KC

contains

integer function TA_KC_Lookback(optInTimePeriod, optInATRPeriod, optInNbDev) result(ta_ret)
   integer, value :: optInTimePeriod
   integer, value :: optInATRPeriod
   real(dp), value :: optInNbDev
   integer :: emaLookback
   integer :: atrLookback
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInATRPeriod == TA_INTEGER_DEFAULT) then
      optInATRPeriod = 10
   else if ((optInATRPeriod < 1) .or. (optInATRPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInNbDev == (-4e+37_dp)) then
      optInNbDev = 2
   else if (.not. ((optInNbDev >= (-3e+37_dp)) .and. (optInNbDev <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   emaLookback = TA_EMA_Lookback(optInTimePeriod)
   atrLookback = TA_ATR_Lookback(optInATRPeriod)
   ta_ret = merge(emaLookback, atrLookback, (emaLookback > atrLookback))
   return
end function TA_KC_Lookback

integer function TA_KC(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, optInATRPeriod, optInNbDev, outBegIdx,  &
   outNBElement, outRealUpperBand, outRealMiddleBand, outRealLowerBand) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   integer, value :: optInATRPeriod
   real(dp), value :: optInNbDev
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outRealUpperBand(0:)
   real(dp), intent(inout) :: outRealMiddleBand(0:)
   real(dp), intent(inout) :: outRealLowerBand(0:)
   integer :: retCode
   integer :: i
   integer :: lookbackTotal
   integer :: emaLookback
   integer :: tpStartIdx
   integer :: tempBegIdx
   integer :: tempNbElement
   real(dp) :: tempReal
   real(dp) :: middle
   real(dp), allocatable :: tempTP(:)
   real(dp), allocatable :: tempATR(:)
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
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInATRPeriod == TA_INTEGER_DEFAULT) then
      optInATRPeriod = 10
   else if ((optInATRPeriod < 1) .or. (optInATRPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInNbDev == (-4e+37_dp)) then
      optInNbDev = 2
   else if (.not. ((optInNbDev >= (-3e+37_dp)) .and. (optInNbDev <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   emaLookback = TA_EMA_Lookback(optInTimePeriod)
   lookbackTotal = TA_KC_Lookback(optInTimePeriod, optInATRPeriod, optInNbDev)
   if (lookbackTotal > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      tpStartIdx = 0
      emaLookback = startIdx
   else
      tpStartIdx = startIdx - emaLookback
   end if
   if (allocated(tempTP)) deallocate (tempTP)
   allocate (tempTP(0:((endIdx - tpStartIdx) + 1) - 1))
   if (.not. allocated(tempTP)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   if (allocated(tempATR)) deallocate (tempATR)
   allocate (tempATR(0:((endIdx - startIdx) + 1) - 1))
   if (.not. allocated(tempATR)) then
      if (allocated(tempTP)) deallocate (tempTP)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   retCode = TA_TYPPRICE(tpStartIdx, endIdx, inHigh, inLow, inClose, tempBegIdx, tempNbElement, tempTP)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempTP)) deallocate (tempTP)
      if (allocated(tempATR)) deallocate (tempATR)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_ATR(startIdx, endIdx, inHigh, inLow, inClose, optInATRPeriod, tempBegIdx, tempNbElement, tempATR)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempTP)) deallocate (tempTP)
      if (allocated(tempATR)) deallocate (tempATR)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_EMA(emaLookback, (endIdx - tpStartIdx), tempTP, optInTimePeriod, outBegIdx, outNBElement, outRealMiddleBand)
   if ((retCode /= TA_SUCCESS) .or. (outNBElement == 0)) then
      if (allocated(tempTP)) deallocate (tempTP)
      if (allocated(tempATR)) deallocate (tempATR)
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   outBegIdx = startIdx
   do i = 0, outNBElement - 1
      middle = outRealMiddleBand(i)
      tempReal = tempATR(i) * optInNbDev
      outRealUpperBand(i) = middle + tempReal
      outRealLowerBand(i) = middle - tempReal
   end do
   if (allocated(tempTP)) deallocate (tempTP)
   if (allocated(tempATR)) deallocate (tempATR)
   ta_ret = TA_SUCCESS
   return
end function TA_KC

end module ta_func_kc
