!> Balance Of Power (Momentum Indicators): TA-Lib's TA_BOP,
!> translated from its C source (src/ta_func/ta_BOP.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_bop
use ta_common
use ta_defs
implicit none
private
public :: TA_BOP_Lookback, TA_BOP

contains

integer function TA_BOP_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 0
   return
end function TA_BOP_Lookback

integer function TA_BOP(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inOpen(0:)
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: outIdx
   integer :: i
   real(dp) :: tempReal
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
      tempReal = inHigh(i) - inLow(i)
      outReal(outIdx) = (inClose(i) - inOpen(i)) / tempReal
      if (tempReal <= 0.0_dp) then
         outReal(outIdx) = 0.0_dp
      end if
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_BOP

end module ta_func_bop
