!> Engulfing Pattern (Pattern Recognition): TA-Lib's TA_CDLENGULFING,
!> translated from its C source (src/ta_func/ta_CDLENGULFING.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlengulfing
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLENGULFING_Lookback, TA_CDLENGULFING

contains

integer function TA_CDLENGULFING_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 2
   return
end function TA_CDLENGULFING_Lookback

integer function TA_CDLENGULFING(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   lookbackTotal = TA_CDLENGULFING_Lookback()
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
      outInteger(outIdx) = iand(ieor((merge(1, (-1), (inClose(i) >= inOpen(i))) * 80), iand(ieor((merge(1, (-1), (inClose(i) >=  &
         inOpen(i))) * 100), (merge(1, (-1), (inClose(i) >= inOpen(i))) * 80)), (-merge(1, 0, ((inOpen(i) /= inClose((i - 1)))  &
         .and. (inClose(i) /= inOpen((i - 1)))))))), (-merge(1, 0, ((((inClose(i) >= inOpen(i)) .and. (.not. (inClose((i - 1)) >=  &
         inOpen((i - 1))))) .and. (((inClose(i) >= inOpen((i - 1))) .and. (inOpen(i) < inClose((i - 1)))) .or. ((inClose(i) >  &
         inOpen((i - 1))) .and. (inOpen(i) <= inClose((i - 1)))))) .or. (((.not. (inClose(i) >= inOpen(i))) .and. (inClose((i -  &
         1)) >= inOpen((i - 1)))) .and. (((inOpen(i) >= inClose((i - 1))) .and. (inClose(i) < inOpen((i - 1)))) .or. ((inOpen(i)  &
         > inClose((i - 1))) .and. (inClose(i) <= inOpen((i - 1))))))))))
      outIdx = outIdx + 1
      i = i + 1
      if (.not. (i <= endIdx)) exit
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CDLENGULFING

end module ta_func_cdlengulfing
