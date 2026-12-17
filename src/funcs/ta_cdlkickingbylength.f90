!> Kicking - bull/bear determined by the longer marubozu (Pattern Recognition): TA-Lib's TA_CDLKICKINGBYLENGTH,
!> translated from its C source (src/ta_func/ta_CDLKICKINGBYLENGTH.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlkickingbylength
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLKICKINGBYLENGTH_Lookback, TA_CDLKICKINGBYLENGTH

contains

integer function TA_CDLKICKINGBYLENGTH_Lookback() result(ta_ret)
   integer :: BodyLong_avgPeriod
   integer :: ShadowVeryShort_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   ShadowVeryShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryShort)%avgPeriod
   ta_ret = merge(ShadowVeryShort_avgPeriod, BodyLong_avgPeriod, (ShadowVeryShort_avgPeriod > BodyLong_avgPeriod)) + 1
   return
end function TA_CDLKICKINGBYLENGTH_Lookback

integer function TA_CDLKICKINGBYLENGTH(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: ShadowVeryShortPeriodTotal(0:2 - 1)
   real(dp) :: BodyLongPeriodTotal(0:2 - 1)
   real(dp) :: BodyLongPeriodTotalRange0
   real(dp) :: BodyLongPeriodTotalTrailRange0
   real(dp) :: BodyLongPeriodTotalRange1
   real(dp) :: BodyLongPeriodTotalTrailRange1
   real(dp) :: ShadowVeryShortPeriodTotalRange0
   real(dp) :: ShadowVeryShortPeriodTotalTrailRange0
   real(dp) :: ShadowVeryShortPeriodTotalRange1
   real(dp) :: ShadowVeryShortPeriodTotalTrailRange1
   integer :: i
   integer :: outIdx
   integer :: ShadowVeryShortTrailingIdx
   integer :: BodyLongTrailingIdx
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
   lookbackTotal = TA_CDLKICKINGBYLENGTH_Lookback()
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
      ShadowVeryShortPeriodTotal(1) = 0
      ShadowVeryShortPeriodTotal(0) = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      BodyLongPeriodTotal(1) = 0
      BodyLongPeriodTotal(0) = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(0) = ShadowVeryShortPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
            1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
            inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
            1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         BodyLongPeriodTotal(0) = BodyLongPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      BodyLongPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
         merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
         (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
         (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
         (TA_RangeType_RealBody == TA_RangeType_RealBody))
      BodyLongPeriodTotalTrailRange1 = merge(abs((inClose((BodyLongTrailingIdx - 1)) - inOpen((BodyLongTrailingIdx - 1)))),  &
         merge((inHigh((BodyLongTrailingIdx - 1)) - inLow((BodyLongTrailingIdx - 1))), merge(((inHigh((BodyLongTrailingIdx - 1))  &
         - merge(inClose((BodyLongTrailingIdx - 1)), inOpen((BodyLongTrailingIdx - 1)), (inClose((BodyLongTrailingIdx - 1)) >=  &
         inOpen((BodyLongTrailingIdx - 1))))) + (merge(inOpen((BodyLongTrailingIdx - 1)), inClose((BodyLongTrailingIdx - 1)),  &
         (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1)))) - inLow((BodyLongTrailingIdx - 1)))), real(0,  &
         dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
         (TA_RangeType_RealBody == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
         1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
         (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
         (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow  &
         == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalTrailRange1 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 1)) -  &
         inOpen((ShadowVeryShortTrailingIdx - 1)))), merge((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
         inLow((ShadowVeryShortTrailingIdx - 1))), merge(((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
         merge(inClose((ShadowVeryShortTrailingIdx - 1)), inOpen((ShadowVeryShortTrailingIdx - 1)),  &
         (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1))))) +  &
         (merge(inOpen((ShadowVeryShortTrailingIdx - 1)), inClose((ShadowVeryShortTrailingIdx - 1)),  &
         (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1)))) -  &
         inLow((ShadowVeryShortTrailingIdx - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
         (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
      do
         if ((merge(1, 0, (merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) /= merge(1, 0, (inClose(i) >= inOpen(i))))) +  &
            merge(1, 0, (((.not. (inClose((i - 1)) >= inOpen((i - 1)))) .and. (inLow(i) > inHigh((i - 1)))) .or. ((inClose((i -  &
            1)) >= inOpen((i - 1))) .and. (inHigh(i) < inLow((i - 1))))))) == 2) then
            outInteger(outIdx) = merge((merge(1, (-1), (inClose(merge(i, (i - 1), (abs((inClose(i) - inOpen(i))) >  &
               abs((inClose((i - 1)) - inOpen((i - 1))))))) >= inOpen(merge(i, (i - 1), (abs((inClose(i) - inOpen(i))) >  &
               abs((inClose((i - 1)) - inOpen((i - 1))))))))) * 100), 0, ((((((abs((inClose((i - 1)) - inOpen((i - 1)))) >  &
               ((BodyLong_factor * merge((BodyLongPeriodTotal(1) / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i -  &
               1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows)))) .and. ((inHigh((i - 1)) -  &
               merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(1) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp)))  &
               / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. ((merge(inOpen((i - 1)),  &
               inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(1) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp)))  &
               / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) >  &
               ((BodyLong_factor * merge((BodyLongPeriodTotal(0) / BodyLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows))))) .and. ((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) <  &
               ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(0) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), &
               (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. ((merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
               - inLow(i)) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(0) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), &
               (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotalRange0 = merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
            merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) -  &
            inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         BodyLongPeriodTotalTrailRange0 = merge(abs((inClose(BodyLongTrailingIdx) - inOpen(BodyLongTrailingIdx))),  &
            merge((inHigh(BodyLongTrailingIdx) - inLow(BodyLongTrailingIdx)), merge(((inHigh(BodyLongTrailingIdx) -  &
            merge(inClose(BodyLongTrailingIdx), inOpen(BodyLongTrailingIdx), (inClose(BodyLongTrailingIdx) >=  &
            inOpen(BodyLongTrailingIdx)))) + (merge(inOpen(BodyLongTrailingIdx), inClose(BodyLongTrailingIdx),  &
            (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx))) - inLow(BodyLongTrailingIdx))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + (BodyLongPeriodTotalRange1 - BodyLongPeriodTotalTrailRange1)
         BodyLongPeriodTotal(0) = BodyLongPeriodTotal(0) + (BodyLongPeriodTotalRange0 - BodyLongPeriodTotalTrailRange0)
         BodyLongPeriodTotalRange1 = BodyLongPeriodTotalRange0
         BodyLongPeriodTotalTrailRange1 = BodyLongPeriodTotalTrailRange0
         ShadowVeryShortPeriodTotalRange0 = merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotalTrailRange0 = merge(abs((inClose(ShadowVeryShortTrailingIdx) -  &
            inOpen(ShadowVeryShortTrailingIdx))), merge((inHigh(ShadowVeryShortTrailingIdx) - inLow(ShadowVeryShortTrailingIdx)),  &
            merge(((inHigh(ShadowVeryShortTrailingIdx) - merge(inClose(ShadowVeryShortTrailingIdx),  &
            inOpen(ShadowVeryShortTrailingIdx), (inClose(ShadowVeryShortTrailingIdx) >= inOpen(ShadowVeryShortTrailingIdx)))) +  &
            (merge(inOpen(ShadowVeryShortTrailingIdx), inClose(ShadowVeryShortTrailingIdx), (inClose(ShadowVeryShortTrailingIdx)  &
            >= inOpen(ShadowVeryShortTrailingIdx))) - inLow(ShadowVeryShortTrailingIdx))), real(0, dp), (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
            TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + (ShadowVeryShortPeriodTotalRange1 -  &
            ShadowVeryShortPeriodTotalTrailRange1)
         ShadowVeryShortPeriodTotal(0) = ShadowVeryShortPeriodTotal(0) + (ShadowVeryShortPeriodTotalRange0 -  &
            ShadowVeryShortPeriodTotalTrailRange0)
         ShadowVeryShortPeriodTotalRange1 = ShadowVeryShortPeriodTotalRange0
         ShadowVeryShortPeriodTotalTrailRange1 = ShadowVeryShortPeriodTotalTrailRange0
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      ShadowVeryShortPeriodTotal(1) = 0
      ShadowVeryShortPeriodTotal(0) = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      BodyLongPeriodTotal(1) = 0
      BodyLongPeriodTotal(0) = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
            (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(0) = ShadowVeryShortPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
            1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
            inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
            1)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody))
         BodyLongPeriodTotal(0) = BodyLongPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)),  &
            (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      BodyLongPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
         merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
         (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
         (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
         TA_RangeType_RealBody))
      BodyLongPeriodTotalTrailRange1 = merge(abs((inClose((BodyLongTrailingIdx - 1)) - inOpen((BodyLongTrailingIdx - 1)))),  &
         merge((inHigh((BodyLongTrailingIdx - 1)) - inLow((BodyLongTrailingIdx - 1))), merge(((inHigh((BodyLongTrailingIdx - 1))  &
         - merge(inClose((BodyLongTrailingIdx - 1)), inOpen((BodyLongTrailingIdx - 1)), (inClose((BodyLongTrailingIdx - 1)) >=  &
         inOpen((BodyLongTrailingIdx - 1))))) + (merge(inOpen((BodyLongTrailingIdx - 1)), inClose((BodyLongTrailingIdx - 1)),  &
         (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1)))) - inLow((BodyLongTrailingIdx - 1)))), real(0,  &
         dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType  &
         == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
         1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
         (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
         (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
         (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalTrailRange1 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 1)) -  &
         inOpen((ShadowVeryShortTrailingIdx - 1)))), merge((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
         inLow((ShadowVeryShortTrailingIdx - 1))), merge(((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
         merge(inClose((ShadowVeryShortTrailingIdx - 1)), inOpen((ShadowVeryShortTrailingIdx - 1)),  &
         (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1))))) +  &
         (merge(inOpen((ShadowVeryShortTrailingIdx - 1)), inClose((ShadowVeryShortTrailingIdx - 1)),  &
         (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1)))) -  &
         inLow((ShadowVeryShortTrailingIdx - 1)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
         (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
      do
         if ((merge(1, 0, (merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) /= merge(1, 0, (inClose(i) >= inOpen(i))))) +  &
            merge(1, 0, (((.not. (inClose((i - 1)) >= inOpen((i - 1)))) .and. (inLow(i) > inHigh((i - 1)))) .or. ((inClose((i -  &
            1)) >= inOpen((i - 1))) .and. (inHigh(i) < inLow((i - 1))))))) == 2) then
            outInteger(outIdx) = merge((merge(1, (-1), (inClose(merge(i, (i - 1), (abs((inClose(i) - inOpen(i))) >  &
               abs((inClose((i - 1)) - inOpen((i - 1))))))) >= inOpen(merge(i, (i - 1), (abs((inClose(i) - inOpen(i))) >  &
               abs((inClose((i - 1)) - inOpen((i - 1))))))))) * 100), 0, ((((((abs((inClose((i - 1)) - inOpen((i - 1)))) >  &
               ((BodyLong_factor * merge((BodyLongPeriodTotal(1) / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i -  &
               1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType ==  &
               TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (BodyLong_rangeType == TA_RangeType_Shadows)))) .and. ((inHigh((i - 1)) - merge(inClose((i -  &
               1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(1) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody)),  &
               (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowVeryShort_rangeType ==  &
               TA_RangeType_Shadows))))) .and. ((merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))  &
               - inLow((i - 1))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(1) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1))  &
               - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)),  &
               inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) >  &
               ((BodyLong_factor * merge((BodyLongPeriodTotal(0) / BodyLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType ==  &
               TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType ==  &
               TA_RangeType_Shadows))))) .and. ((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) <  &
               ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(0) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), &
               (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows))))) .and. ((merge(inOpen(i), inClose(i), (inClose(i)  &
               >= inOpen(i))) - inLow(i)) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(0) /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
               merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody)),  &
               (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowVeryShort_rangeType ==  &
               TA_RangeType_Shadows))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotalRange0 = merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
            merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) -  &
            inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), &
            (BodyLong_rangeType == TA_RangeType_RealBody))
         BodyLongPeriodTotalTrailRange0 = merge(abs((inClose(BodyLongTrailingIdx) - inOpen(BodyLongTrailingIdx))),  &
            merge((inHigh(BodyLongTrailingIdx) - inLow(BodyLongTrailingIdx)), merge(((inHigh(BodyLongTrailingIdx) -  &
            merge(inClose(BodyLongTrailingIdx), inOpen(BodyLongTrailingIdx), (inClose(BodyLongTrailingIdx) >=  &
            inOpen(BodyLongTrailingIdx)))) + (merge(inOpen(BodyLongTrailingIdx), inClose(BodyLongTrailingIdx),  &
            (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx))) - inLow(BodyLongTrailingIdx))), real(0, dp),  &
            (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
            TA_RangeType_RealBody))
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + (BodyLongPeriodTotalRange1 - BodyLongPeriodTotalTrailRange1)
         BodyLongPeriodTotal(0) = BodyLongPeriodTotal(0) + (BodyLongPeriodTotalRange0 - BodyLongPeriodTotalTrailRange0)
         BodyLongPeriodTotalRange1 = BodyLongPeriodTotalRange0
         BodyLongPeriodTotalTrailRange1 = BodyLongPeriodTotalTrailRange0
         ShadowVeryShortPeriodTotalRange0 = merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotalTrailRange0 = merge(abs((inClose(ShadowVeryShortTrailingIdx) -  &
            inOpen(ShadowVeryShortTrailingIdx))), merge((inHigh(ShadowVeryShortTrailingIdx) - inLow(ShadowVeryShortTrailingIdx)),  &
            merge(((inHigh(ShadowVeryShortTrailingIdx) - merge(inClose(ShadowVeryShortTrailingIdx),  &
            inOpen(ShadowVeryShortTrailingIdx), (inClose(ShadowVeryShortTrailingIdx) >= inOpen(ShadowVeryShortTrailingIdx)))) +  &
            (merge(inOpen(ShadowVeryShortTrailingIdx), inClose(ShadowVeryShortTrailingIdx), (inClose(ShadowVeryShortTrailingIdx)  &
            >= inOpen(ShadowVeryShortTrailingIdx))) - inLow(ShadowVeryShortTrailingIdx))), real(0, dp),  &
            (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
            (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + (ShadowVeryShortPeriodTotalRange1 -  &
            ShadowVeryShortPeriodTotalTrailRange1)
         ShadowVeryShortPeriodTotal(0) = ShadowVeryShortPeriodTotal(0) + (ShadowVeryShortPeriodTotalRange0 -  &
            ShadowVeryShortPeriodTotalTrailRange0)
         ShadowVeryShortPeriodTotalRange1 = ShadowVeryShortPeriodTotalRange0
         ShadowVeryShortPeriodTotalTrailRange1 = ShadowVeryShortPeriodTotalTrailRange0
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLKICKINGBYLENGTH

end module ta_func_cdlkickingbylength
