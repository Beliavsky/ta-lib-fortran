!> Central Pivot Range (Overlap Studies): TA-Lib's TA_CPR,
!> translated from its C source (src/ta_func/ta_CPR.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cpr
use ta_common
use ta_defs
implicit none
private
public :: TA_CPR_Lookback, TA_CPR

contains

integer function TA_CPR_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 1
   return
end function TA_CPR_Lookback

integer function TA_CPR(startIdx, endIdx, inHigh, inLow, inClose, outBegIdx, outNBElement, outRealUpperBand, outRealMiddleBand,  &
   outRealLowerBand) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outRealUpperBand(0:)
   real(dp), intent(inout) :: outRealMiddleBand(0:)
   real(dp), intent(inout) :: outRealLowerBand(0:)
   integer :: i
   integer :: outIdx
   real(dp) :: h
   real(dp) :: l
   real(dp) :: c
   real(dp) :: p
   real(dp) :: bc
   real(dp) :: tc
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (startIdx < 1) then
      startIdx = 1
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   do i = startIdx, endIdx
      h = inHigh((i - 1))
      l = inLow((i - 1))
      c = inClose((i - 1))
      p = ((h + l) + c) / 3.0_dp
      bc = (h + l) / 2.0_dp
      tc = (p - bc) + p
      outRealMiddleBand(outIdx) = p
      outRealUpperBand(outIdx) = merge(bc, tc, (tc < bc))
      outRealLowerBand(outIdx) = merge(tc, bc, (tc < bc))
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CPR

end module ta_func_cpr
