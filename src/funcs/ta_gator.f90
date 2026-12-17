!> Gator Oscillator (Momentum Indicators): TA-Lib's TA_GATOR,
!> translated from its C source (src/ta_func/ta_GATOR.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_gator
use ta_common
use ta_defs
use ta_func_medprice
use ta_func_rma
implicit none
private
public :: TA_GATOR_Lookback, TA_GATOR

contains

integer function TA_GATOR_Lookback(optInJawPeriod, optInJawShift, optInTeethPeriod, optInTeethShift, optInLipsPeriod,  &
   optInLipsShift) result(ta_ret)
   integer, value :: optInJawPeriod
   integer, value :: optInJawShift
   integer, value :: optInTeethPeriod
   integer, value :: optInTeethShift
   integer, value :: optInLipsPeriod
   integer, value :: optInLipsShift
   integer :: backJaw
   integer :: backTeethUpper
   integer :: backTeethLower
   integer :: backLips
   integer :: lookback
   integer :: legLookback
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
   backJaw = 0
   backTeethUpper = 0
   if (optInJawShift > optInTeethShift) then
      backJaw = optInJawShift - optInTeethShift
   else
      backTeethUpper = optInTeethShift - optInJawShift
   end if
   backTeethLower = 0
   backLips = 0
   if (optInTeethShift > optInLipsShift) then
      backTeethLower = optInTeethShift - optInLipsShift
   else
      backLips = optInLipsShift - optInTeethShift
   end if
   lookback = TA_RMA_Lookback(optInJawPeriod) + backJaw
   legLookback = TA_RMA_Lookback(optInTeethPeriod) + backTeethUpper
   if (legLookback > lookback) then
      lookback = legLookback
   end if
   legLookback = TA_RMA_Lookback(optInTeethPeriod) + backTeethLower
   if (legLookback > lookback) then
      lookback = legLookback
   end if
   legLookback = TA_RMA_Lookback(optInLipsPeriod) + backLips
   if (legLookback > lookback) then
      lookback = legLookback
   end if
   ta_ret = lookback
   return
end function TA_GATOR_Lookback

integer function TA_GATOR(startIdx, endIdx, inHigh, inLow, optInJawPeriod, optInJawShift, optInTeethPeriod, optInTeethShift,  &
   optInLipsPeriod, optInLipsShift, outBegIdx, outNBElement, outUpper, outLower) result(ta_ret)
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
   real(dp), intent(inout) :: outUpper(0:)
   real(dp), intent(inout) :: outLower(0:)
   integer :: retCode
   integer :: i
   integer :: nbElement
   integer :: maxBack
   integer :: lookbackTotal
   integer :: mpStartIdx
   integer :: localStart
   integer :: localEnd
   integer :: backJaw
   integer :: backTeethUpper
   integer :: backTeethLower
   integer :: backLips
   integer :: tempBegIdx
   integer :: tempNbElement
   real(dp), allocatable :: tempMP(:)
   real(dp), allocatable :: tempA(:)
   real(dp), allocatable :: tempB(:)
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
   lookbackTotal = TA_GATOR_Lookback(optInJawPeriod, optInJawShift, optInTeethPeriod, optInTeethShift, optInLipsPeriod,  &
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
   backJaw = 0
   backTeethUpper = 0
   if (optInJawShift > optInTeethShift) then
      backJaw = optInJawShift - optInTeethShift
   else
      backTeethUpper = optInTeethShift - optInJawShift
   end if
   backTeethLower = 0
   backLips = 0
   if (optInTeethShift > optInLipsShift) then
      backTeethLower = optInTeethShift - optInLipsShift
   else
      backLips = optInLipsShift - optInTeethShift
   end if
   maxBack = backJaw + backTeethUpper
   if ((backTeethLower + backLips) > maxBack) then
      maxBack = backTeethLower + backLips
   end if
   mpStartIdx = startIdx - lookbackTotal
   localStart = lookbackTotal
   localEnd = endIdx - mpStartIdx
   nbElement = (endIdx - startIdx) + 1
   if (allocated(tempMP)) deallocate (tempMP)
   allocate (tempMP(0:((endIdx - mpStartIdx) + 1) - 1))
   if (.not. allocated(tempMP)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   if (allocated(tempA)) deallocate (tempA)
   allocate (tempA(0:(nbElement + maxBack) - 1))
   if (.not. allocated(tempA)) then
      if (allocated(tempMP)) deallocate (tempMP)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   if (allocated(tempB)) deallocate (tempB)
   allocate (tempB(0:(nbElement + maxBack) - 1))
   if (.not. allocated(tempB)) then
      if (allocated(tempMP)) deallocate (tempMP)
      if (allocated(tempA)) deallocate (tempA)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   retCode = TA_MEDPRICE(mpStartIdx, endIdx, inHigh, inLow, tempBegIdx, tempNbElement, tempMP)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempMP)) deallocate (tempMP)
      if (allocated(tempA)) deallocate (tempA)
      if (allocated(tempB)) deallocate (tempB)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_RMA((localStart - backJaw), localEnd, tempMP, optInJawPeriod, tempBegIdx, tempNbElement, tempA)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempMP)) deallocate (tempMP)
      if (allocated(tempA)) deallocate (tempA)
      if (allocated(tempB)) deallocate (tempB)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_RMA((localStart - backTeethUpper), localEnd, tempMP, optInTeethPeriod, tempBegIdx, tempNbElement, tempB)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempMP)) deallocate (tempMP)
      if (allocated(tempA)) deallocate (tempA)
      if (allocated(tempB)) deallocate (tempB)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   do i = 0, nbElement - 1
      outUpper(i) = abs((tempA(i) - tempB(i)))
   end do
   retCode = TA_RMA((localStart - backTeethLower), localEnd, tempMP, optInTeethPeriod, tempBegIdx, tempNbElement, tempA)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempMP)) deallocate (tempMP)
      if (allocated(tempA)) deallocate (tempA)
      if (allocated(tempB)) deallocate (tempB)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_RMA((localStart - backLips), localEnd, tempMP, optInLipsPeriod, tempBegIdx, tempNbElement, tempB)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempMP)) deallocate (tempMP)
      if (allocated(tempA)) deallocate (tempA)
      if (allocated(tempB)) deallocate (tempB)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   do i = 0, nbElement - 1
      outLower(i) = merge((tempA(i) - tempB(i)), (tempB(i) - tempA(i)), (tempA(i) < tempB(i)))
   end do
   if (allocated(tempMP)) deallocate (tempMP)
   if (allocated(tempA)) deallocate (tempA)
   if (allocated(tempB)) deallocate (tempB)
   outBegIdx = startIdx
   outNBElement = nbElement
   ta_ret = TA_SUCCESS
   return
end function TA_GATOR

end module ta_func_gator
