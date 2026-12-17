!> Hikkake Pattern (Pattern Recognition): TA-Lib's TA_CDLHIKKAKE,
!> translated from its C source (src/ta_func/ta_CDLHIKKAKE.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlhikkake
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLHIKKAKE_Lookback, TA_CDLHIKKAKE

contains

integer function TA_CDLHIKKAKE_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 5
   return
end function TA_CDLHIKKAKE_Lookback

integer function TA_CDLHIKKAKE(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   integer :: patternResult
   integer :: cd
   real(dp) :: savedHigh
   real(dp) :: savedLow
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   savedHigh = 0.0_dp
   savedLow = 0.0_dp
   lookbackTotal = TA_CDLHIKKAKE_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   cd = 0
   patternResult = 0
   i = startIdx - 3
   do while (i < startIdx)
      if (((inHigh((i - 1)) < inHigh((i - 2))) .and. (inLow((i - 1)) > inLow((i - 2)))) .and. (((inHigh(i) < inHigh((i - 1)))  &
         .and. (inLow(i) < inLow((i - 1)))) .or. ((inHigh(i) > inHigh((i - 1))) .and. (inLow(i) > inLow((i - 1)))))) then
         patternResult = 100 * merge(1, (-1), (inHigh(i) < inHigh((i - 1))))
         savedHigh = inHigh((i - 1))
         savedLow = inLow((i - 1))
         cd = 4
      else if ((cd > 0) .and. (((patternResult > 0) .and. (inClose(i) > savedHigh)) .or. ((patternResult < 0) .and. (inClose(i) <  &
         savedLow)))) then
         cd = 0
      end if
      if (cd > 0) then
         cd = cd - 1
      end if
      i = i + 1
   end do
   i = startIdx
   outIdx = 0
   do
      if (((inHigh((i - 1)) < inHigh((i - 2))) .and. (inLow((i - 1)) > inLow((i - 2)))) .and. (((inHigh(i) < inHigh((i - 1)))  &
         .and. (inLow(i) < inLow((i - 1)))) .or. ((inHigh(i) > inHigh((i - 1))) .and. (inLow(i) > inLow((i - 1)))))) then
         patternResult = 100 * merge(1, (-1), (inHigh(i) < inHigh((i - 1))))
         savedHigh = inHigh((i - 1))
         savedLow = inLow((i - 1))
         cd = 4
         outInteger(outIdx) = patternResult
         outIdx = outIdx + 1
      else if ((cd > 0) .and. (((patternResult > 0) .and. (inClose(i) > savedHigh)) .or. ((patternResult < 0) .and. (inClose(i) <  &
         savedLow)))) then
         outInteger(outIdx) = patternResult + (100 * merge(1, (-1), (patternResult > 0)))
         outIdx = outIdx + 1
         cd = 0
      else
         outInteger(outIdx) = 0
         outIdx = outIdx + 1
      end if
      if (cd > 0) then
         cd = cd - 1
      end if
      i = i + 1
      if (.not. (i <= endIdx)) exit
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CDLHIKKAKE

end module ta_func_cdlhikkake
