!> Median Price (Price Transform): TA-Lib's TA_MEDPRICE,
!> translated from its C source (src/ta_func/ta_MEDPRICE.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_medprice
use ta_common
use ta_defs
implicit none
private
public :: TA_MEDPRICE_Lookback, TA_MEDPRICE

contains

integer function TA_MEDPRICE_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 0
   return
end function TA_MEDPRICE_Lookback

integer function TA_MEDPRICE(startIdx, endIdx, inHigh, inLow, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: outIdx
   integer :: i
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   outIdx = 0
   do i = startIdx, endIdx
      outReal(outIdx) = (inHigh(i) + inLow(i)) / 2.0_dp
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MEDPRICE

end module ta_func_medprice
