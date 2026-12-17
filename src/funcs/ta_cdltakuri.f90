!> Takuri (Dragonfly Doji with very long lower shadow) (Pattern Recognition): TA-Lib's TA_CDLTAKURI,
!> translated from its C source (src/ta_func/ta_CDLTAKURI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdltakuri
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLTAKURI_Lookback, TA_CDLTAKURI

contains

integer function TA_CDLTAKURI_Lookback() result(ta_ret)
   integer :: BodyDoji_avgPeriod
   integer :: ShadowVeryLong_avgPeriod
   integer :: ShadowVeryShort_avgPeriod
   ta_ret = 0
   BodyDoji_avgPeriod = TA_Globals%candleSettings(TA_BodyDoji)%avgPeriod
   ShadowVeryLong_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryLong)%avgPeriod
   ShadowVeryShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryShort)%avgPeriod
   ta_ret = merge(merge(BodyDoji_avgPeriod, ShadowVeryShort_avgPeriod, (BodyDoji_avgPeriod > ShadowVeryShort_avgPeriod)),  &
      ShadowVeryLong_avgPeriod, (merge(BodyDoji_avgPeriod, ShadowVeryShort_avgPeriod, (BodyDoji_avgPeriod >  &
      ShadowVeryShort_avgPeriod)) > ShadowVeryLong_avgPeriod))
   return
end function TA_CDLTAKURI_Lookback

integer function TA_CDLTAKURI(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: BodyDojiPeriodTotal
   real(dp) :: ShadowVeryShortPeriodTotal
   real(dp) :: ShadowVeryLongPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: BodyDojiTrailingIdx
   integer :: ShadowVeryShortTrailingIdx
   integer :: ShadowVeryLongTrailingIdx
   integer :: lookbackTotal
   integer :: BodyDoji_rangeType
   integer :: BodyDoji_avgPeriod
   real(dp) :: BodyDoji_factor
   integer :: ShadowVeryLong_rangeType
   integer :: ShadowVeryLong_avgPeriod
   real(dp) :: ShadowVeryLong_factor
   integer :: ShadowVeryShort_rangeType
   integer :: ShadowVeryShort_avgPeriod
   real(dp) :: ShadowVeryShort_factor
   ta_ret = 0
   BodyDoji_rangeType = TA_Globals%candleSettings(TA_BodyDoji)%rangeType
   BodyDoji_avgPeriod = TA_Globals%candleSettings(TA_BodyDoji)%avgPeriod
   BodyDoji_factor = TA_Globals%candleSettings(TA_BodyDoji)%factor
   ShadowVeryLong_rangeType = TA_Globals%candleSettings(TA_ShadowVeryLong)%rangeType
   ShadowVeryLong_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryLong)%avgPeriod
   ShadowVeryLong_factor = TA_Globals%candleSettings(TA_ShadowVeryLong)%factor
   ShadowVeryShort_rangeType = TA_Globals%candleSettings(TA_ShadowVeryShort)%rangeType
   ShadowVeryShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryShort)%avgPeriod
   ShadowVeryShort_factor = TA_Globals%candleSettings(TA_ShadowVeryShort)%factor
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   lookbackTotal = TA_CDLTAKURI_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (((BodyDoji_rangeType == TA_RangeType_HighLow) .and. (ShadowVeryLong_rangeType == TA_RangeType_RealBody)) .and.  &
      (ShadowVeryShort_rangeType == TA_RangeType_HighLow)) then
      BodyDojiPeriodTotal = 0
      BodyDojiTrailingIdx = startIdx - BodyDoji_avgPeriod
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      ShadowVeryLongPeriodTotal = 0
      ShadowVeryLongTrailingIdx = startIdx - ShadowVeryLong_avgPeriod
      i = BodyDojiTrailingIdx
      do while (i < startIdx)
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowVeryLongTrailingIdx
      do while (i < startIdx)
         ShadowVeryLongPeriodTotal = ShadowVeryLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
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
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i))))  &
               < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal / ShadowVeryShort_avgPeriod), merge(abs((inClose(i)  &
               - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >=  &
               inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)))) .and. ((merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
               - inLow(i)) > ((ShadowVeryLong_factor * merge((ShadowVeryLongPeriodTotal / ShadowVeryLong_avgPeriod),  &
               merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), &
               (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
               (TA_RangeType_RealBody == TA_RangeType_RealBody)), (ShadowVeryLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_RealBody == TA_RangeType_Shadows))))))))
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
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(ShadowVeryShortTrailingIdx) - inOpen(ShadowVeryShortTrailingIdx))),  &
            merge((inHigh(ShadowVeryShortTrailingIdx) - inLow(ShadowVeryShortTrailingIdx)),  &
            merge(((inHigh(ShadowVeryShortTrailingIdx) - merge(inClose(ShadowVeryShortTrailingIdx),  &
            inOpen(ShadowVeryShortTrailingIdx), (inClose(ShadowVeryShortTrailingIdx) >= inOpen(ShadowVeryShortTrailingIdx)))) +  &
            (merge(inOpen(ShadowVeryShortTrailingIdx), inClose(ShadowVeryShortTrailingIdx), (inClose(ShadowVeryShortTrailingIdx)  &
            >= inOpen(ShadowVeryShortTrailingIdx))) - inLow(ShadowVeryShortTrailingIdx))), real(0, dp), (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
            TA_RangeType_RealBody)))
         ShadowVeryLongPeriodTotal = ShadowVeryLongPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(ShadowVeryLongTrailingIdx) - inOpen(ShadowVeryLongTrailingIdx))),  &
            merge((inHigh(ShadowVeryLongTrailingIdx) - inLow(ShadowVeryLongTrailingIdx)),  &
            merge(((inHigh(ShadowVeryLongTrailingIdx) - merge(inClose(ShadowVeryLongTrailingIdx),  &
            inOpen(ShadowVeryLongTrailingIdx), (inClose(ShadowVeryLongTrailingIdx) >= inOpen(ShadowVeryLongTrailingIdx)))) +  &
            (merge(inOpen(ShadowVeryLongTrailingIdx), inClose(ShadowVeryLongTrailingIdx), (inClose(ShadowVeryLongTrailingIdx) >=  &
            inOpen(ShadowVeryLongTrailingIdx))) - inLow(ShadowVeryLongTrailingIdx))), real(0, dp), (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
            TA_RangeType_RealBody)))
         i = i + 1
         BodyDojiTrailingIdx = BodyDojiTrailingIdx + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         ShadowVeryLongTrailingIdx = ShadowVeryLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyDojiPeriodTotal = 0
      BodyDojiTrailingIdx = startIdx - BodyDoji_avgPeriod
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      ShadowVeryLongPeriodTotal = 0
      ShadowVeryLongTrailingIdx = startIdx - ShadowVeryLong_avgPeriod
      i = BodyDojiTrailingIdx
      do while (i < startIdx)
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyDoji_rangeType == TA_RangeType_Shadows)),  &
            (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowVeryLongTrailingIdx
      do while (i < startIdx)
         ShadowVeryLongPeriodTotal = ShadowVeryLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowVeryLong_rangeType == TA_RangeType_Shadows)), &
            (ShadowVeryLong_rangeType == TA_RangeType_HighLow)), (ShadowVeryLong_rangeType == TA_RangeType_RealBody))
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
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i))))  &
               < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal / ShadowVeryShort_avgPeriod), merge(abs((inClose(i)  &
               - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >=  &
               inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows)))) .and. ((merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i)) > ((ShadowVeryLong_factor * merge((ShadowVeryLongPeriodTotal / ShadowVeryLong_avgPeriod),  &
               merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), &
               (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (ShadowVeryLong_rangeType == TA_RangeType_Shadows)), (ShadowVeryLong_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryLong_rangeType == TA_RangeType_RealBody)), (ShadowVeryLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryLong_rangeType == TA_RangeType_Shadows))))))))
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
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_RealBody)) - merge(abs((inClose(ShadowVeryShortTrailingIdx) - inOpen(ShadowVeryShortTrailingIdx))),  &
            merge((inHigh(ShadowVeryShortTrailingIdx) - inLow(ShadowVeryShortTrailingIdx)),  &
            merge(((inHigh(ShadowVeryShortTrailingIdx) - merge(inClose(ShadowVeryShortTrailingIdx),  &
            inOpen(ShadowVeryShortTrailingIdx), (inClose(ShadowVeryShortTrailingIdx) >= inOpen(ShadowVeryShortTrailingIdx)))) +  &
            (merge(inOpen(ShadowVeryShortTrailingIdx), inClose(ShadowVeryShortTrailingIdx), (inClose(ShadowVeryShortTrailingIdx)  &
            >= inOpen(ShadowVeryShortTrailingIdx))) - inLow(ShadowVeryShortTrailingIdx))), real(0, dp),  &
            (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
            (ShadowVeryShort_rangeType == TA_RangeType_RealBody)))
         ShadowVeryLongPeriodTotal = ShadowVeryLongPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowVeryLong_rangeType == TA_RangeType_Shadows)), &
            (ShadowVeryLong_rangeType == TA_RangeType_HighLow)), (ShadowVeryLong_rangeType == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(ShadowVeryLongTrailingIdx) - inOpen(ShadowVeryLongTrailingIdx))),  &
            merge((inHigh(ShadowVeryLongTrailingIdx) - inLow(ShadowVeryLongTrailingIdx)),  &
            merge(((inHigh(ShadowVeryLongTrailingIdx) - merge(inClose(ShadowVeryLongTrailingIdx),  &
            inOpen(ShadowVeryLongTrailingIdx), (inClose(ShadowVeryLongTrailingIdx) >= inOpen(ShadowVeryLongTrailingIdx)))) +  &
            (merge(inOpen(ShadowVeryLongTrailingIdx), inClose(ShadowVeryLongTrailingIdx), (inClose(ShadowVeryLongTrailingIdx) >=  &
            inOpen(ShadowVeryLongTrailingIdx))) - inLow(ShadowVeryLongTrailingIdx))), real(0, dp), (ShadowVeryLong_rangeType ==  &
            TA_RangeType_Shadows)), (ShadowVeryLong_rangeType == TA_RangeType_HighLow)), (ShadowVeryLong_rangeType ==  &
            TA_RangeType_RealBody)))
         i = i + 1
         BodyDojiTrailingIdx = BodyDojiTrailingIdx + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         ShadowVeryLongTrailingIdx = ShadowVeryLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLTAKURI

end module ta_func_cdltakuri
