!> Closing Marubozu (Pattern Recognition): TA-Lib's TA_CDLCLOSINGMARUBOZU,
!> translated from its C source (src/ta_func/ta_CDLCLOSINGMARUBOZU.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlclosingmarubozu
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLCLOSINGMARUBOZU_Lookback, TA_CDLCLOSINGMARUBOZU

contains

integer function TA_CDLCLOSINGMARUBOZU_Lookback() result(ta_ret)
   integer :: BodyLong_avgPeriod
   integer :: ShadowVeryShort_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   ShadowVeryShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryShort)%avgPeriod
   ta_ret = merge(BodyLong_avgPeriod, ShadowVeryShort_avgPeriod, (BodyLong_avgPeriod > ShadowVeryShort_avgPeriod))
   return
end function TA_CDLCLOSINGMARUBOZU_Lookback

integer function TA_CDLCLOSINGMARUBOZU(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: BodyLongPeriodTotal
   real(dp) :: ShadowVeryShortPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: BodyLongTrailingIdx
   integer :: ShadowVeryShortTrailingIdx
   integer :: lookbackTotal
   integer :: BodyLong_rangeType
   integer :: BodyLong_avgPeriod
   real(dp) :: BodyLong_factor
   integer :: ShadowVeryShort_rangeType
   integer :: ShadowVeryShort_avgPeriod
   real(dp) :: ShadowVeryShort_factor
   ta_ret = 0
   BodyLong_rangeType = TA_Globals%candleSettings(TA_BodyLong)%rangeType
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyLong_factor = TA_Globals%candleSettings(TA_BodyLong)%factor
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
   lookbackTotal = TA_CDLCLOSINGMARUBOZU_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if ((BodyLong_rangeType == TA_RangeType_RealBody) .and. (ShadowVeryShort_rangeType == TA_RangeType_HighLow)) then
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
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
      outIdx = 0
      do
         outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, ((abs((inClose(i) -  &
            inOpen(i))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose(i) -  &
            inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >=  &
            inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)))) .and. (((inClose(i) >= inOpen(i)) .and. ((inHigh(i) -  &
            merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) < ((ShadowVeryShort_factor *  &
            merge((ShadowVeryShortPeriodTotal / ShadowVeryShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i)  &
            - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)),  &
            (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))  &
            .or. ((.not. (inClose(i) >= inOpen(i))) .and. ((merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i)) <  &
            ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal / ShadowVeryShort_avgPeriod), merge(abs((inClose(i) -  &
            inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >=  &
            inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows))))))))))
         outIdx = outIdx + 1
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyLongTrailingIdx) - inOpen(BodyLongTrailingIdx))), merge((inHigh(BodyLongTrailingIdx) -  &
            inLow(BodyLongTrailingIdx)), merge(((inHigh(BodyLongTrailingIdx) - merge(inClose(BodyLongTrailingIdx),  &
            inOpen(BodyLongTrailingIdx), (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx)))) +  &
            (merge(inOpen(BodyLongTrailingIdx), inClose(BodyLongTrailingIdx), (inClose(BodyLongTrailingIdx) >=  &
            inOpen(BodyLongTrailingIdx))) - inLow(BodyLongTrailingIdx))), real(0, dp), (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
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
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)),  &
            (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody))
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
      outIdx = 0
      do
         outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, ((abs((inClose(i) -  &
            inOpen(i))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose(i) -  &
            inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >=  &
            inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
            (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
            TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType ==  &
            TA_RangeType_Shadows)))) .and. (((inClose(i) >= inOpen(i)) .and. ((inHigh(i) - merge(inClose(i), inOpen(i),  &
            (inClose(i) >= inOpen(i)))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal /  &
            ShadowVeryShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
            merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) -  &
            inLow(i))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /=  &
            0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows))))) .or. ((.not. (inClose(i) >=  &
            inOpen(i))) .and. ((merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i)) < ((ShadowVeryShort_factor *  &
            merge((ShadowVeryShortPeriodTotal / ShadowVeryShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i)  &
            - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowVeryShort_rangeType  &
            == TA_RangeType_Shadows))))))))))
         outIdx = outIdx + 1
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)),  &
            (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyLongTrailingIdx) - inOpen(BodyLongTrailingIdx))), merge((inHigh(BodyLongTrailingIdx) -  &
            inLow(BodyLongTrailingIdx)), merge(((inHigh(BodyLongTrailingIdx) - merge(inClose(BodyLongTrailingIdx),  &
            inOpen(BodyLongTrailingIdx), (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx)))) +  &
            (merge(inOpen(BodyLongTrailingIdx), inClose(BodyLongTrailingIdx), (inClose(BodyLongTrailingIdx) >=  &
            inOpen(BodyLongTrailingIdx))) - inLow(BodyLongTrailingIdx))), real(0, dp), (BodyLong_rangeType ==  &
            TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)))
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
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLCLOSINGMARUBOZU

end module ta_func_cdlclosingmarubozu
