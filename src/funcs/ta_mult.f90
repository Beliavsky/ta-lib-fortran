!> Vector Arithmetic Mult (Math Operators): TA-Lib's TA_MULT,
!> translated from its C source (src/ta_func/ta_MULT.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_mult
use ta_common
use ta_defs
implicit none
private
public :: TA_MULT_Lookback, TA_MULT

contains

integer function TA_MULT_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 0
   return
end function TA_MULT_Lookback

integer function TA_MULT(startIdx, endIdx, inReal0, inReal1, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal0(0:)
   real(dp), intent(in) :: inReal1(0:)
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
   i = startIdx
   do while (i <= endIdx)
      outReal(outIdx) = inReal0(i) * inReal1(i)
      outIdx = outIdx + 1
      i = i + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MULT

end module ta_func_mult
