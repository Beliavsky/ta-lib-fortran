!> Ichimoku Kinko Hyo (Overlap Studies): TA-Lib's TA_ICHIMOKU,
!> translated from its C source (src/ta_func/ta_ICHIMOKU.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_ichimoku
use ta_common
use ta_defs
use ta_func_medprice
use ta_func_midprice
implicit none
private
public :: TA_ICHIMOKU_Lookback, TA_ICHIMOKU

contains

integer function TA_ICHIMOKU_Lookback(optInTenkanPeriod, optInKijunPeriod, optInSenkouBPeriod) result(ta_ret)
   integer, value :: optInTenkanPeriod
   integer, value :: optInKijunPeriod
   integer, value :: optInSenkouBPeriod
   integer :: longest
   ta_ret = 0
   if (optInTenkanPeriod == TA_INTEGER_DEFAULT) then
      optInTenkanPeriod = 9
   else if ((optInTenkanPeriod < 2) .or. (optInTenkanPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInKijunPeriod == TA_INTEGER_DEFAULT) then
      optInKijunPeriod = 26
   else if ((optInKijunPeriod < 2) .or. (optInKijunPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSenkouBPeriod == TA_INTEGER_DEFAULT) then
      optInSenkouBPeriod = 52
   else if ((optInSenkouBPeriod < 2) .or. (optInSenkouBPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   longest = optInTenkanPeriod
   if (optInKijunPeriod > longest) then
      longest = optInKijunPeriod
   end if
   if (optInSenkouBPeriod > longest) then
      longest = optInSenkouBPeriod
   end if
   ta_ret = longest - 1
   return
end function TA_ICHIMOKU_Lookback

integer function TA_ICHIMOKU(startIdx, endIdx, inHigh, inLow, optInTenkanPeriod, optInKijunPeriod, optInSenkouBPeriod, outBegIdx,  &
   outNBElement, outTenkanSen, outKijunSen, outSenkouSpanA, outSenkouSpanB) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   integer, value :: optInTenkanPeriod
   integer, value :: optInKijunPeriod
   integer, value :: optInSenkouBPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outTenkanSen(0:)
   real(dp), intent(inout) :: outKijunSen(0:)
   real(dp), intent(inout) :: outSenkouSpanA(0:)
   real(dp), intent(inout) :: outSenkouSpanB(0:)
   integer :: retCode
   integer :: lookbackTotal
   integer :: n
   integer :: i
   integer :: tempBegIdx
   integer :: tempNbElement
   real(dp), allocatable :: tempT(:)
   real(dp), allocatable :: tempK(:)
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInTenkanPeriod == TA_INTEGER_DEFAULT) then
      optInTenkanPeriod = 9
   else if ((optInTenkanPeriod < 2) .or. (optInTenkanPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInKijunPeriod == TA_INTEGER_DEFAULT) then
      optInKijunPeriod = 26
   else if ((optInKijunPeriod < 2) .or. (optInKijunPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSenkouBPeriod == TA_INTEGER_DEFAULT) then
      optInSenkouBPeriod = 52
   else if ((optInSenkouBPeriod < 2) .or. (optInSenkouBPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_ICHIMOKU_Lookback(optInTenkanPeriod, optInKijunPeriod, optInSenkouBPeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   n = (endIdx - startIdx) + 1
   if (allocated(tempT)) deallocate (tempT)
   allocate (tempT(0:n - 1))
   if (.not. allocated(tempT)) then
      ta_ret = TA_ALLOC_ERR
      return
   end if
   if (allocated(tempK)) deallocate (tempK)
   allocate (tempK(0:n - 1))
   if (.not. allocated(tempK)) then
      if (allocated(tempT)) deallocate (tempT)
      ta_ret = TA_ALLOC_ERR
      return
   end if
   retCode = TA_MIDPRICE(startIdx, endIdx, inHigh, inLow, optInTenkanPeriod, tempBegIdx, tempNbElement, tempT)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempT)) deallocate (tempT)
      if (allocated(tempK)) deallocate (tempK)
      ta_ret = retCode
      return
   end if
   retCode = TA_MIDPRICE(startIdx, endIdx, inHigh, inLow, optInKijunPeriod, tempBegIdx, tempNbElement, tempK)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempT)) deallocate (tempT)
      if (allocated(tempK)) deallocate (tempK)
      ta_ret = retCode
      return
   end if
   retCode = TA_MIDPRICE(startIdx, endIdx, inHigh, inLow, optInSenkouBPeriod, tempBegIdx, tempNbElement, outSenkouSpanB)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempT)) deallocate (tempT)
      if (allocated(tempK)) deallocate (tempK)
      ta_ret = retCode
      return
   end if
   retCode = TA_MEDPRICE(0, (n - 1), tempT, tempK, tempBegIdx, tempNbElement, outSenkouSpanA)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempT)) deallocate (tempT)
      if (allocated(tempK)) deallocate (tempK)
      ta_ret = retCode
      return
   end if
   do i = 0, n - 1
      outTenkanSen(i) = tempT(i)
      outKijunSen(i) = tempK(i)
   end do
   if (allocated(tempT)) deallocate (tempT)
   if (allocated(tempK)) deallocate (tempK)
   outBegIdx = startIdx
   outNBElement = n
   ta_ret = TA_SUCCESS
   return
end function TA_ICHIMOKU

end module ta_func_ichimoku
