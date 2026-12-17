!> Zig Zag (Overlap Studies): TA-Lib's TA_ZIGZAG,
!> translated from its C source (src/ta_func/ta_ZIGZAG.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_zigzag
use ta_common
use ta_defs
implicit none
private
public :: TA_ZIGZAG_Lookback, TA_ZIGZAG

contains

integer function TA_ZIGZAG_Lookback(optInSensitivity, optInMinTrendLength) result(ta_ret)
   real(dp), value :: optInSensitivity
   integer, value :: optInMinTrendLength
   ta_ret = 0
   if (optInSensitivity == (-4e+37_dp)) then
      optInSensitivity = 5
   else if (.not. ((optInSensitivity >= 0e0_dp) .and. (optInSensitivity <= 1e2_dp))) then
      ta_ret = -1
      return
   end if
   if (optInMinTrendLength == TA_INTEGER_DEFAULT) then
      optInMinTrendLength = 1
   else if ((optInMinTrendLength < 1) .or. (optInMinTrendLength > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInMinTrendLength
   return
end function TA_ZIGZAG_Lookback

integer function TA_ZIGZAG(startIdx, endIdx, inHigh, inLow, optInSensitivity, optInMinTrendLength, outBegIdx, outNBElement,  &
   outZigZag, outTrend, outPivotIdx) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), value :: optInSensitivity
   integer, value :: optInMinTrendLength
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outZigZag(0:)
   integer, intent(inout) :: outTrend(0:)
   integer, intent(inout) :: outPivotIdx(0:)
   integer :: lookbackTotal
   integer :: today
   integer :: outIdx
   integer :: trend
   integer :: barsSincePivot
   integer :: barIdx
   integer :: isExt
   real(dp) :: s
   real(dp) :: up
   real(dp) :: dn
   real(dp) :: pivot
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInSensitivity == (-4e+37_dp)) then
      optInSensitivity = 5
   else if (.not. ((optInSensitivity >= 0e0_dp) .and. (optInSensitivity <= 1e2_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInMinTrendLength == TA_INTEGER_DEFAULT) then
      optInMinTrendLength = 1
   else if ((optInMinTrendLength < 1) .or. (optInMinTrendLength > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_ZIGZAG_Lookback(optInSensitivity, optInMinTrendLength)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   s = optInSensitivity / 100.0_dp
   up = 1.0_dp + s
   dn = 1.0_dp - s
   today = startIdx - lookbackTotal
   trend = -1
   pivot = inLow(today)
   barIdx = today
   barsSincePivot = 0
   today = today + 1
   outIdx = 0
   do while (today <= endIdx)
      barsSincePivot = barsSincePivot + 1
      barIdx = barIdx + 1
      if (trend == (-1)) then
         if ((inHigh(today) >= (pivot * up)) .and. (barsSincePivot >= optInMinTrendLength)) then
            trend = 1
            pivot = inHigh(today)
            barsSincePivot = 0
         else
            isExt = merge(1, 0, (inLow(today) <= pivot))
            pivot = merge(pivot, inLow(today), (pivot < inLow(today)))
            barsSincePivot = barsSincePivot - (isExt * barsSincePivot)
         end if
      else if ((inLow(today) <= (pivot * dn)) .and. (barsSincePivot >= optInMinTrendLength)) then
         trend = -1
         pivot = inLow(today)
         barsSincePivot = 0
      else
         isExt = merge(1, 0, (inHigh(today) >= pivot))
         pivot = merge(pivot, inHigh(today), (pivot > inHigh(today)))
         barsSincePivot = barsSincePivot - (isExt * barsSincePivot)
      end if
      if (today >= startIdx) then
         outZigZag(outIdx) = pivot
         outTrend(outIdx) = trend
         outPivotIdx(outIdx) = barIdx - barsSincePivot
         outIdx = outIdx + 1
      end if
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_ZIGZAG

end module ta_func_zigzag
