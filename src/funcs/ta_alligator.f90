!> Williams Alligator (Overlap Studies): TA-Lib's TA_ALLIGATOR,
!> translated from its C source (src/ta_func/ta_ALLIGATOR.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_alligator
use ta_common
use ta_defs
use ta_func_medprice
use ta_func_rma
implicit none
private
public :: TA_ALLIGATOR_Lookback, TA_ALLIGATOR

contains

integer function TA_ALLIGATOR_Lookback(optInJawPeriod, optInJawShift, optInTeethPeriod, optInTeethShift, optInLipsPeriod,  &
   optInLipsShift) result(ta_ret)
   integer, value :: optInJawPeriod
   integer, value :: optInJawShift
   integer, value :: optInTeethPeriod
   integer, value :: optInTeethShift
   integer, value :: optInLipsPeriod
   integer, value :: optInLipsShift
   integer :: jawLookback
   integer :: teethLookback
   integer :: lipsLookback
   integer :: lookback
   ta_ret = 0
   if (optInJawPeriod == TA_INTEGER_DEFAULT) then
      optInJawPeriod = 13
   else if ((optInJawPeriod < 1) .or. (optInJawPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInJawShift == TA_INTEGER_DEFAULT) then
      optInJawShift = 8
   else if ((optInJawShift < 0) .or. (optInJawShift > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInTeethPeriod == TA_INTEGER_DEFAULT) then
      optInTeethPeriod = 8
   else if ((optInTeethPeriod < 1) .or. (optInTeethPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInTeethShift == TA_INTEGER_DEFAULT) then
      optInTeethShift = 5
   else if ((optInTeethShift < 0) .or. (optInTeethShift > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInLipsPeriod == TA_INTEGER_DEFAULT) then
      optInLipsPeriod = 5
   else if ((optInLipsPeriod < 1) .or. (optInLipsPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInLipsShift == TA_INTEGER_DEFAULT) then
      optInLipsShift = 3
   else if ((optInLipsShift < 0) .or. (optInLipsShift > 100000)) then
      ta_ret = -1
      return
   end if
   jawLookback = TA_RMA_Lookback(optInJawPeriod)
   teethLookback = TA_RMA_Lookback(optInTeethPeriod)
   lipsLookback = TA_RMA_Lookback(optInLipsPeriod)
   lookback = merge(jawLookback, teethLookback, (jawLookback > teethLookback))
   ta_ret = merge(lookback, lipsLookback, (lookback > lipsLookback))
   return
end function TA_ALLIGATOR_Lookback

integer function TA_ALLIGATOR(startIdx, endIdx, inHigh, inLow, optInJawPeriod, optInJawShift, optInTeethPeriod, optInTeethShift,  &
   optInLipsPeriod, optInLipsShift, outBegIdx, outNBElement, outJaw, outTeeth, outLips) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   integer, value :: optInJawPeriod
   integer, value :: optInJawShift
   integer, value :: optInTeethPeriod
   integer, value :: optInTeethShift
   integer, value :: optInLipsPeriod
   integer, value :: optInLipsShift
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outJaw(0:)
   real(dp), intent(inout) :: outTeeth(0:)
   real(dp), intent(inout) :: outLips(0:)
   integer :: retCode
   integer :: lookbackTotal
   integer :: mpStartIdx
   integer :: tempBegIdx
   integer :: tempNbElement
   real(dp), allocatable :: tempMP(:)
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInJawPeriod == TA_INTEGER_DEFAULT) then
      optInJawPeriod = 13
   else if ((optInJawPeriod < 1) .or. (optInJawPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInJawShift == TA_INTEGER_DEFAULT) then
      optInJawShift = 8
   else if ((optInJawShift < 0) .or. (optInJawShift > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInTeethPeriod == TA_INTEGER_DEFAULT) then
      optInTeethPeriod = 8
   else if ((optInTeethPeriod < 1) .or. (optInTeethPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInTeethShift == TA_INTEGER_DEFAULT) then
      optInTeethShift = 5
   else if ((optInTeethShift < 0) .or. (optInTeethShift > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInLipsPeriod == TA_INTEGER_DEFAULT) then
      optInLipsPeriod = 5
   else if ((optInLipsPeriod < 1) .or. (optInLipsPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInLipsShift == TA_INTEGER_DEFAULT) then
      optInLipsShift = 3
   else if ((optInLipsShift < 0) .or. (optInLipsShift > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_ALLIGATOR_Lookback(optInJawPeriod, optInJawShift, optInTeethPeriod, optInTeethShift, optInLipsPeriod,  &
      optInLipsShift)
   if (lookbackTotal > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   mpStartIdx = startIdx - lookbackTotal
   if (allocated(tempMP)) deallocate (tempMP)
   allocate (tempMP(0:((endIdx - mpStartIdx) + 1) - 1))
   if (.not. allocated(tempMP)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   retCode = TA_MEDPRICE(mpStartIdx, endIdx, inHigh, inLow, tempBegIdx, tempNbElement, tempMP)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempMP)) deallocate (tempMP)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_RMA(lookbackTotal, (endIdx - mpStartIdx), tempMP, optInJawPeriod, tempBegIdx, tempNbElement, outJaw)
   if ((retCode /= TA_SUCCESS) .or. (tempNbElement == 0)) then
      if (allocated(tempMP)) deallocate (tempMP)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_RMA(lookbackTotal, (endIdx - mpStartIdx), tempMP, optInTeethPeriod, tempBegIdx, tempNbElement, outTeeth)
   if ((retCode /= TA_SUCCESS) .or. (tempNbElement == 0)) then
      if (allocated(tempMP)) deallocate (tempMP)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_RMA(lookbackTotal, (endIdx - mpStartIdx), tempMP, optInLipsPeriod, tempBegIdx, tempNbElement, outLips)
   if ((retCode /= TA_SUCCESS) .or. (tempNbElement == 0)) then
      if (allocated(tempMP)) deallocate (tempMP)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   if (allocated(tempMP)) deallocate (tempMP)
   outBegIdx = startIdx
   outNBElement = tempNbElement
   ta_ret = TA_SUCCESS
   return
end function TA_ALLIGATOR

end module ta_func_alligator
