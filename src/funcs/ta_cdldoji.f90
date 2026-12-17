!> Doji (Pattern Recognition): TA-Lib's TA_CDLDOJI,
!> translated from its C source (src/ta_func/ta_CDLDOJI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdldoji
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLDOJI_Lookback, TA_CDLDOJI

contains

integer function TA_CDLDOJI_Lookback() result(ta_ret)
   integer :: BodyDoji_avgPeriod
   ta_ret = 0
   BodyDoji_avgPeriod = TA_Globals%candleSettings(TA_BodyDoji)%avgPeriod
   ta_ret = BodyDoji_avgPeriod
   return
end function TA_CDLDOJI_Lookback

integer function TA_CDLDOJI(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inOpen(0:)
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   integer, intent(inout) :: outInteger(0:)
   real(dp) :: BodyDojiPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: BodyDojiTrailingIdx
   integer :: lookbackTotal
   integer :: BodyDoji_rangeType
   integer :: BodyDoji_avgPeriod
   real(dp) :: BodyDoji_factor
   ta_ret = 0
   BodyDoji_rangeType = TA_Globals%candleSettings(TA_BodyDoji)%rangeType
   BodyDoji_avgPeriod = TA_Globals%candleSettings(TA_BodyDoji)%avgPeriod
   BodyDoji_factor = TA_Globals%candleSettings(TA_BodyDoji)%factor
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   lookbackTotal = TA_CDLDOJI_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (BodyDoji_rangeType == TA_RangeType_RealBody) then
      BodyDojiPeriodTotal = 0
      BodyDojiTrailingIdx = startIdx - BodyDoji_avgPeriod
      i = BodyDojiTrailingIdx
      do while (i < startIdx)
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      outIdx = 0
      do
         if (abs((inClose(i) - inOpen(i))) <= ((BodyDoji_factor * merge((BodyDojiPeriodTotal / BodyDoji_avgPeriod),  &
            merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i),  &
            (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)))) then
            outInteger(outIdx) = 100
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyDojiTrailingIdx) - inOpen(BodyDojiTrailingIdx))), merge((inHigh(BodyDojiTrailingIdx) -  &
            inLow(BodyDojiTrailingIdx)), merge(((inHigh(BodyDojiTrailingIdx) - merge(inClose(BodyDojiTrailingIdx),  &
            inOpen(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >= inOpen(BodyDojiTrailingIdx)))) +  &
            (merge(inOpen(BodyDojiTrailingIdx), inClose(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >=  &
            inOpen(BodyDojiTrailingIdx))) - inLow(BodyDojiTrailingIdx))), real(0, dp), (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
            TA_RangeType_RealBody)))
         i = i + 1
         BodyDojiTrailingIdx = BodyDojiTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (BodyDoji_rangeType == TA_RangeType_HighLow) then
      BodyDojiPeriodTotal = 0
      BodyDojiTrailingIdx = startIdx - BodyDoji_avgPeriod
      i = BodyDojiTrailingIdx
      do while (i < startIdx)
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      outIdx = 0
      do
         if (abs((inClose(i) - inOpen(i))) <= ((BodyDoji_factor * merge((BodyDojiPeriodTotal / BodyDoji_avgPeriod),  &
            merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i),  &
            (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)))) then
            outInteger(outIdx) = 100
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyDojiTrailingIdx) - inOpen(BodyDojiTrailingIdx))), merge((inHigh(BodyDojiTrailingIdx) -  &
            inLow(BodyDojiTrailingIdx)), merge(((inHigh(BodyDojiTrailingIdx) - merge(inClose(BodyDojiTrailingIdx),  &
            inOpen(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >= inOpen(BodyDojiTrailingIdx)))) +  &
            (merge(inOpen(BodyDojiTrailingIdx), inClose(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >=  &
            inOpen(BodyDojiTrailingIdx))) - inLow(BodyDojiTrailingIdx))), real(0, dp), (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
            TA_RangeType_RealBody)))
         i = i + 1
         BodyDojiTrailingIdx = BodyDojiTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (BodyDoji_rangeType == TA_RangeType_Shadows) then
      BodyDojiPeriodTotal = 0
      BodyDojiTrailingIdx = startIdx - BodyDoji_avgPeriod
      i = BodyDojiTrailingIdx
      do while (i < startIdx)
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
            (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
         i = i + 1
      end do
      outIdx = 0
      do
         if (abs((inClose(i) - inOpen(i))) <= ((BodyDoji_factor * merge((BodyDojiPeriodTotal / BodyDoji_avgPeriod),  &
            merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i),  &
            (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)))) then
            outInteger(outIdx) = 100
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
            (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyDojiTrailingIdx) - inOpen(BodyDojiTrailingIdx))), merge((inHigh(BodyDojiTrailingIdx) -  &
            inLow(BodyDojiTrailingIdx)), merge(((inHigh(BodyDojiTrailingIdx) - merge(inClose(BodyDojiTrailingIdx),  &
            inOpen(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >= inOpen(BodyDojiTrailingIdx)))) +  &
            (merge(inOpen(BodyDojiTrailingIdx), inClose(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >=  &
            inOpen(BodyDojiTrailingIdx))) - inLow(BodyDojiTrailingIdx))), real(0, dp), (TA_RangeType_Shadows ==  &
            TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows ==  &
            TA_RangeType_RealBody)))
         i = i + 1
         BodyDojiTrailingIdx = BodyDojiTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyDojiPeriodTotal = 0
      BodyDojiTrailingIdx = startIdx - BodyDoji_avgPeriod
      i = BodyDojiTrailingIdx
      do while (i < startIdx)
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyDoji_rangeType == TA_RangeType_Shadows)),  &
            (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      outIdx = 0
      do
         if (abs((inClose(i) - inOpen(i))) <= ((BodyDoji_factor * merge((BodyDojiPeriodTotal / BodyDoji_avgPeriod),  &
            merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i),  &
            (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
            (BodyDoji_rangeType == TA_RangeType_Shadows)), (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType ==  &
            TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyDoji_rangeType ==  &
            TA_RangeType_Shadows)))) then
            outInteger(outIdx) = 100
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyDoji_rangeType == TA_RangeType_Shadows)),  &
            (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyDojiTrailingIdx) - inOpen(BodyDojiTrailingIdx))), merge((inHigh(BodyDojiTrailingIdx) -  &
            inLow(BodyDojiTrailingIdx)), merge(((inHigh(BodyDojiTrailingIdx) - merge(inClose(BodyDojiTrailingIdx),  &
            inOpen(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >= inOpen(BodyDojiTrailingIdx)))) +  &
            (merge(inOpen(BodyDojiTrailingIdx), inClose(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >=  &
            inOpen(BodyDojiTrailingIdx))) - inLow(BodyDojiTrailingIdx))), real(0, dp), (BodyDoji_rangeType ==  &
            TA_RangeType_Shadows)), (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody)))
         i = i + 1
         BodyDojiTrailingIdx = BodyDojiTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLDOJI

end module ta_func_cdldoji
