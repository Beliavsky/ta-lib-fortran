!> Average Directional Movement Index Rating (Momentum Indicators): TA-Lib's TA_ADXR,
!> translated from its C source (src/ta_func/ta_ADXR.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_adxr
use ta_common
use ta_defs
use ta_func_adx
implicit none
private
public :: TA_ADXR_Lookback, TA_ADXR

contains

integer function TA_ADXR_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInTimePeriod > 1) then
      ta_ret = (optInTimePeriod + TA_ADX_Lookback(optInTimePeriod)) - 1
      return
   else
      ta_ret = 3
      return
   end if
end function TA_ADXR_Lookback

integer function TA_ADXR(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp), allocatable :: adx(:)
   integer :: adxrLookback
   integer :: outIdx
   integer :: nbElement
   integer :: retCode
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
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   adxrLookback = TA_ADXR_Lookback(optInTimePeriod)
   if (startIdx < adxrLookback) then
      startIdx = adxrLookback
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (allocated(adx)) deallocate (adx)
   allocate (adx(0:((endIdx - startIdx) + optInTimePeriod) - 1))
   if (.not. allocated(adx)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   retCode = TA_ADX((startIdx - (optInTimePeriod - 1)), endIdx, inHigh, inLow, inClose, optInTimePeriod, outBegIdx, outNBElement,  &
      adx)
   if (retCode /= TA_SUCCESS) then
      if (allocated(adx)) deallocate (adx)
      ta_ret = retCode
      return
   end if
   nbElement = outNBElement - (optInTimePeriod - 1)
   do outIdx = 0, nbElement - 1
      outReal(outIdx) = (adx((outIdx + (optInTimePeriod - 1))) + adx(outIdx)) / 2.0_dp
   end do
   if (allocated(adx)) deallocate (adx)
   outBegIdx = startIdx
   outNBElement = nbElement
   ta_ret = TA_SUCCESS
   return
end function TA_ADXR

end module ta_func_adxr
