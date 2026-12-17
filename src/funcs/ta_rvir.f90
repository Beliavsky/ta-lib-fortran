!> Relative Volatility Index, refined high/low form (Volatility Indicators): TA-Lib's TA_RVIR,
!> translated from its C source (src/ta_func/ta_RVIR.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_rvir
use ta_common
use ta_defs
use ta_func_rvi
implicit none
private
public :: TA_RVIR_Lookback, TA_RVIR

contains

integer function TA_RVIR_Lookback(optInTimePeriod, optInStdDevPeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   integer, value :: optInStdDevPeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInStdDevPeriod == TA_INTEGER_DEFAULT) then
      optInStdDevPeriod = 10
   else if ((optInStdDevPeriod < 2) .or. (optInStdDevPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_RVI_Lookback(optInTimePeriod, optInStdDevPeriod)
   return
end function TA_RVIR_Lookback

integer function TA_RVIR(startIdx, endIdx, inHigh, inLow, optInTimePeriod, optInStdDevPeriod, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   integer, value :: optInTimePeriod
   integer, value :: optInStdDevPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp), allocatable :: tempHigh(:)
   integer :: retCode
   integer :: i
   integer :: lookbackTotal
   integer :: tempBegIdx
   integer :: tempNbElement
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
      optInTimePeriod = 14
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInStdDevPeriod == TA_INTEGER_DEFAULT) then
      optInStdDevPeriod = 10
   else if ((optInStdDevPeriod < 2) .or. (optInStdDevPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_RVIR_Lookback(optInTimePeriod, optInStdDevPeriod)
   if (lookbackTotal > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   if (allocated(tempHigh)) deallocate (tempHigh)
   allocate (tempHigh(0:((endIdx - startIdx) + 1) - 1))
   if (.not. allocated(tempHigh)) then
      ta_ret = TA_ALLOC_ERR
      return
   end if
   retCode = TA_RVI(startIdx, endIdx, inHigh, optInTimePeriod, optInStdDevPeriod, tempBegIdx, tempNbElement, tempHigh)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempHigh)) deallocate (tempHigh)
      ta_ret = retCode
      return
   end if
   retCode = TA_RVI(startIdx, endIdx, inLow, optInTimePeriod, optInStdDevPeriod, outBegIdx, outNBElement, outReal)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempHigh)) deallocate (tempHigh)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   do i = 0, outNBElement - 1
      outReal(i) = 0.5_dp * (tempHigh(i) + outReal(i))
   end do
   if (allocated(tempHigh)) deallocate (tempHigh)
   ta_ret = TA_SUCCESS
   return
end function TA_RVIR

end module ta_func_rvir
