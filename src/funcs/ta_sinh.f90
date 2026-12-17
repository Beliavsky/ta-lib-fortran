!> Vector Trigonometric Sinh (Math Transform): TA-Lib's TA_SINH,
!> translated from its C source (src/ta_func/ta_SINH.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_sinh
use ta_common
use ta_defs
implicit none
private
public :: TA_SINH_Lookback, TA_SINH

contains

integer function TA_SINH_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 0
   return
end function TA_SINH_Lookback

integer function TA_SINH(startIdx, endIdx, inReal, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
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
   i = startIdx
   outIdx = 0
   do
      if (.not. (i <= endIdx)) exit
      outReal(outIdx) = sinh(inReal(i))
      i = i + 1
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_SINH

end module ta_func_sinh
