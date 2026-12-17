!> Three Outside Up/Down (Pattern Recognition): TA-Lib's TA_CDL3OUTSIDE,
!> translated from its C source (src/ta_func/ta_CDL3OUTSIDE.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdl3outside
use ta_common
use ta_defs
implicit none
private
public :: TA_CDL3OUTSIDE_Lookback, TA_CDL3OUTSIDE

contains

integer function TA_CDL3OUTSIDE_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 3
   return
end function TA_CDL3OUTSIDE_Lookback

integer function TA_CDL3OUTSIDE(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inOpen(0:)
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   integer, intent(inout) :: outInteger(0:)
   integer :: i
   integer :: outIdx
   integer :: lookbackTotal
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   lookbackTotal = TA_CDL3OUTSIDE_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   i = startIdx
   outIdx = 0
   do
      outInteger(outIdx) = iand((merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1)))) * 100), (-merge(1, 0, ((((((inClose((i -  &
         1)) >= inOpen((i - 1))) .and. (.not. (inClose((i - 2)) >= inOpen((i - 2))))) .and. (inClose((i - 1)) > inOpen((i - 2))))  &
         .and. (inOpen((i - 1)) < inClose((i - 2)))) .and. (inClose(i) > inClose((i - 1)))) .or. (((((.not. (inClose((i - 1)) >=  &
         inOpen((i - 1)))) .and. (inClose((i - 2)) >= inOpen((i - 2)))) .and. (inOpen((i - 1)) > inClose((i - 2)))) .and.  &
         (inClose((i - 1)) < inOpen((i - 2)))) .and. (inClose(i) < inClose((i - 1))))))))
      outIdx = outIdx + 1
      i = i + 1
      if (.not. (i <= endIdx)) exit
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CDL3OUTSIDE

end module ta_func_cdl3outside
