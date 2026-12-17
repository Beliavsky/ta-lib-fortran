!> Cumulative Sum (Math Operators): TA-Lib's TA_CUMSUM,
!> translated from its C source (src/ta_func/ta_CUMSUM.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cumsum
use ta_common
use ta_defs
implicit none
private
public :: TA_CUMSUM_Lookback, TA_CUMSUM

contains

integer function TA_CUMSUM_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 0
   return
end function TA_CUMSUM_Lookback

integer function TA_CUMSUM(startIdx, endIdx, inReal, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: total
   integer :: i
   integer :: outIdx
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   total = 0.0_dp
   i = startIdx
   outIdx = 0
   do
      if (.not. (i <= endIdx)) exit
      total = total + inReal(i)
      outReal(outIdx) = total
      i = i + 1
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CUMSUM

end module ta_func_cumsum
