!> Separating Lines (Pattern Recognition): TA-Lib's TA_CDLSEPARATINGLINES,
!> translated from its C source (src/ta_func/ta_CDLSEPARATINGLINES.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlseparatinglines
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLSEPARATINGLINES_Lookback, TA_CDLSEPARATINGLINES

contains

integer function TA_CDLSEPARATINGLINES_Lookback() result(ta_ret)
   integer :: BodyLong_avgPeriod
   integer :: Equal_avgPeriod
   integer :: ShadowVeryShort_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   Equal_avgPeriod = TA_Globals%candleSettings(TA_Equal)%avgPeriod
   ShadowVeryShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryShort)%avgPeriod
   ta_ret = merge(merge(ShadowVeryShort_avgPeriod, BodyLong_avgPeriod, (ShadowVeryShort_avgPeriod > BodyLong_avgPeriod)),  &
      Equal_avgPeriod, (merge(ShadowVeryShort_avgPeriod, BodyLong_avgPeriod, (ShadowVeryShort_avgPeriod > BodyLong_avgPeriod)) >  &
      Equal_avgPeriod)) + 1
   return
end function TA_CDLSEPARATINGLINES_Lookback

integer function TA_CDLSEPARATINGLINES(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: ShadowVeryShortPeriodTotal
   real(dp) :: BodyLongPeriodTotal
   real(dp) :: EqualPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: ShadowVeryShortTrailingIdx
   integer :: BodyLongTrailingIdx
   integer :: EqualTrailingIdx
   integer :: lookbackTotal
   integer :: BodyLong_rangeType
   integer :: BodyLong_avgPeriod
   real(dp) :: BodyLong_factor
   integer :: Equal_rangeType
   integer :: Equal_avgPeriod
   real(dp) :: Equal_factor
   integer :: ShadowVeryShort_rangeType
   integer :: ShadowVeryShort_avgPeriod
   real(dp) :: ShadowVeryShort_factor
   ta_ret = 0
   BodyLong_rangeType = TA_Globals%candleSettings(TA_BodyLong)%rangeType
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyLong_factor = TA_Globals%candleSettings(TA_BodyLong)%factor
   Equal_rangeType = TA_Globals%candleSettings(TA_Equal)%rangeType
   Equal_avgPeriod = TA_Globals%candleSettings(TA_Equal)%avgPeriod
   Equal_factor = TA_Globals%candleSettings(TA_Equal)%factor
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
   lookbackTotal = TA_CDLSEPARATINGLINES_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (((BodyLong_rangeType == TA_RangeType_RealBody) .and. (Equal_rangeType == TA_RangeType_HighLow)) .and.  &
      (ShadowVeryShort_rangeType == TA_RangeType_HighLow)) then
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      EqualPeriodTotal = 0
      EqualTrailingIdx = startIdx - Equal_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = EqualTrailingIdx
      do while (i < startIdx)
         EqualPeriodTotal = EqualPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i  &
            - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) /= merge(1, 0, (inClose(i) >= inOpen(i))))) +  &
            merge(1, 0, (inOpen(i) <= (inOpen((i - 1)) + ((Equal_factor * merge((EqualPeriodTotal / Equal_avgPeriod),  &
            merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) -  &
            merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i  &
            - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
            TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows))))))) + merge(1, 0, (inOpen(i) >= (inOpen((i - 1)) - ((Equal_factor * merge((EqualPeriodTotal /  &
            Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows))))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, ((abs((inClose(i) -  &
               inOpen(i))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose(i) -  &
               inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >=  &
               inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
               (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_RealBody == TA_RangeType_Shadows)))) .and. (((inClose(i) >= inOpen(i)) .and. ((merge(inOpen(i),  &
               inClose(i), (inClose(i) >= inOpen(i))) - inLow(i)) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal  &
               / ShadowVeryShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
               - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp)))  &
               / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .or. ((.not. (inClose(i) >= inOpen(i)))  &
               .and. ((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal / ShadowVeryShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
               TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows))))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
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
         EqualPeriodTotal = EqualPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)) - merge(abs((inClose((EqualTrailingIdx - 1)) -  &
            inOpen((EqualTrailingIdx - 1)))), merge((inHigh((EqualTrailingIdx - 1)) - inLow((EqualTrailingIdx - 1))),  &
            merge(((inHigh((EqualTrailingIdx - 1)) - merge(inClose((EqualTrailingIdx - 1)), inOpen((EqualTrailingIdx - 1)),  &
            (inClose((EqualTrailingIdx - 1)) >= inOpen((EqualTrailingIdx - 1))))) + (merge(inOpen((EqualTrailingIdx - 1)),  &
            inClose((EqualTrailingIdx - 1)), (inClose((EqualTrailingIdx - 1)) >= inOpen((EqualTrailingIdx - 1)))) -  &
            inLow((EqualTrailingIdx - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow  &
            == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)))
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         EqualTrailingIdx = EqualTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      EqualPeriodTotal = 0
      EqualTrailingIdx = startIdx - Equal_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)),  &
            (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = EqualTrailingIdx
      do while (i < startIdx)
         EqualPeriodTotal = EqualPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i  &
            - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) /= merge(1, 0, (inClose(i) >= inOpen(i))))) +  &
            merge(1, 0, (inOpen(i) <= (inOpen((i - 1)) + ((Equal_factor * merge((EqualPeriodTotal / Equal_avgPeriod),  &
            merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) -  &
            merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i  &
            - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (Equal_rangeType ==  &
            TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType == TA_RangeType_RealBody)),  &
            (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Equal_rangeType == TA_RangeType_Shadows))))))) + merge(1, 0,  &
            (inOpen(i) >= (inOpen((i - 1)) - ((Equal_factor * merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i -  &
            1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)),  &
            inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i -  &
            1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (Equal_rangeType == TA_RangeType_Shadows)),  &
            (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType == TA_RangeType_RealBody)), (Equal_avgPeriod /=  &
            0.0_dp))) / merge(2.0_dp, 1.0_dp, (Equal_rangeType == TA_RangeType_Shadows))))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, ((abs((inClose(i) -  &
               inOpen(i))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose(i) -  &
               inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >=  &
               inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType  &
               == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType ==  &
               TA_RangeType_Shadows)))) .and. (((inClose(i) >= inOpen(i)) .and. ((merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i)) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
               merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody)),  &
               (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowVeryShort_rangeType ==  &
               TA_RangeType_Shadows))))) .or. ((.not. (inClose(i) >= inOpen(i))) .and. ((inHigh(i) - merge(inClose(i), inOpen(i),  &
               (inClose(i) >= inOpen(i)))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
               merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody)),  &
               (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowVeryShort_rangeType ==  &
               TA_RangeType_Shadows))))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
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
         EqualPeriodTotal = EqualPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody)) - merge(abs((inClose((EqualTrailingIdx - 1)) - inOpen((EqualTrailingIdx - 1)))),  &
            merge((inHigh((EqualTrailingIdx - 1)) - inLow((EqualTrailingIdx - 1))), merge(((inHigh((EqualTrailingIdx - 1)) -  &
            merge(inClose((EqualTrailingIdx - 1)), inOpen((EqualTrailingIdx - 1)), (inClose((EqualTrailingIdx - 1)) >=  &
            inOpen((EqualTrailingIdx - 1))))) + (merge(inOpen((EqualTrailingIdx - 1)), inClose((EqualTrailingIdx - 1)),  &
            (inClose((EqualTrailingIdx - 1)) >= inOpen((EqualTrailingIdx - 1)))) - inLow((EqualTrailingIdx - 1)))), real(0, dp),  &
            (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody)))
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         EqualTrailingIdx = EqualTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLSEPARATINGLINES

end module ta_func_cdlseparatinglines
