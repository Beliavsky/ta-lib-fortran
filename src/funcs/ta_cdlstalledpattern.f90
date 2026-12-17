!> Stalled Pattern (Pattern Recognition): TA-Lib's TA_CDLSTALLEDPATTERN,
!> translated from its C source (src/ta_func/ta_CDLSTALLEDPATTERN.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlstalledpattern
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLSTALLEDPATTERN_Lookback, TA_CDLSTALLEDPATTERN

contains

integer function TA_CDLSTALLEDPATTERN_Lookback() result(ta_ret)
   integer :: BodyLong_avgPeriod
   integer :: BodyShort_avgPeriod
   integer :: Near_avgPeriod
   integer :: ShadowVeryShort_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyShort_avgPeriod = TA_Globals%candleSettings(TA_BodyShort)%avgPeriod
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   ShadowVeryShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryShort)%avgPeriod
   ta_ret = merge(merge(BodyLong_avgPeriod, BodyShort_avgPeriod, (BodyLong_avgPeriod > BodyShort_avgPeriod)),  &
      merge(ShadowVeryShort_avgPeriod, Near_avgPeriod, (ShadowVeryShort_avgPeriod > Near_avgPeriod)), (merge(BodyLong_avgPeriod,  &
      BodyShort_avgPeriod, (BodyLong_avgPeriod > BodyShort_avgPeriod)) > merge(ShadowVeryShort_avgPeriod, Near_avgPeriod,  &
      (ShadowVeryShort_avgPeriod > Near_avgPeriod)))) + 2
   return
end function TA_CDLSTALLEDPATTERN_Lookback

integer function TA_CDLSTALLEDPATTERN(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: BodyLongPeriodTotal(0:3 - 1)
   real(dp) :: NearPeriodTotal(0:3 - 1)
   real(dp) :: BodyLongPeriodTotalRange1
   real(dp) :: BodyLongPeriodTotalTrailRange1
   real(dp) :: BodyLongPeriodTotalRange2
   real(dp) :: BodyLongPeriodTotalTrailRange2
   real(dp) :: NearPeriodTotalRange1
   real(dp) :: NearPeriodTotalTrailRange1
   real(dp) :: NearPeriodTotalRange2
   real(dp) :: NearPeriodTotalTrailRange2
   real(dp) :: BodyShortPeriodTotal
   real(dp) :: ShadowVeryShortPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: BodyLongTrailingIdx
   integer :: BodyShortTrailingIdx
   integer :: ShadowVeryShortTrailingIdx
   integer :: NearTrailingIdx
   integer :: lookbackTotal
   integer :: BodyLong_rangeType
   integer :: BodyLong_avgPeriod
   real(dp) :: BodyLong_factor
   integer :: BodyShort_rangeType
   integer :: BodyShort_avgPeriod
   real(dp) :: BodyShort_factor
   integer :: Near_rangeType
   integer :: Near_avgPeriod
   real(dp) :: Near_factor
   integer :: ShadowVeryShort_rangeType
   integer :: ShadowVeryShort_avgPeriod
   real(dp) :: ShadowVeryShort_factor
   ta_ret = 0
   BodyLong_rangeType = TA_Globals%candleSettings(TA_BodyLong)%rangeType
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyLong_factor = TA_Globals%candleSettings(TA_BodyLong)%factor
   BodyShort_rangeType = TA_Globals%candleSettings(TA_BodyShort)%rangeType
   BodyShort_avgPeriod = TA_Globals%candleSettings(TA_BodyShort)%avgPeriod
   BodyShort_factor = TA_Globals%candleSettings(TA_BodyShort)%factor
   Near_rangeType = TA_Globals%candleSettings(TA_Near)%rangeType
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   Near_factor = TA_Globals%candleSettings(TA_Near)%factor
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
   lookbackTotal = TA_CDLSTALLEDPATTERN_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if ((((BodyLong_rangeType == TA_RangeType_RealBody) .and. (BodyShort_rangeType == TA_RangeType_RealBody)) .and.  &
      (Near_rangeType == TA_RangeType_HighLow)) .and. (ShadowVeryShort_rangeType == TA_RangeType_HighLow)) then
      BodyLongPeriodTotal(2) = 0
      BodyLongPeriodTotal(1) = 0
      BodyLongPeriodTotal(0) = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      BodyShortPeriodTotal = 0
      BodyShortTrailingIdx = startIdx - BodyShort_avgPeriod
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      NearPeriodTotal(2) = 0
      NearPeriodTotal(1) = 0
      NearPeriodTotal(0) = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal(2) = BodyLongPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
            2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
            inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
            2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
            1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
            inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
            1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyShortTrailingIdx
      do while (i < startIdx)
         BodyShortPeriodTotal = BodyShortPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal(2) = NearPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         NearPeriodTotal(1) = NearPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      BodyLongPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
         merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
         (TA_RangeType_RealBody == TA_RangeType_RealBody))
      BodyLongPeriodTotalTrailRange2 = merge(abs((inClose((BodyLongTrailingIdx - 2)) - inOpen((BodyLongTrailingIdx - 2)))),  &
         merge((inHigh((BodyLongTrailingIdx - 2)) - inLow((BodyLongTrailingIdx - 2))), merge(((inHigh((BodyLongTrailingIdx - 2))  &
         - merge(inClose((BodyLongTrailingIdx - 2)), inOpen((BodyLongTrailingIdx - 2)), (inClose((BodyLongTrailingIdx - 2)) >=  &
         inOpen((BodyLongTrailingIdx - 2))))) + (merge(inOpen((BodyLongTrailingIdx - 2)), inClose((BodyLongTrailingIdx - 2)),  &
         (inClose((BodyLongTrailingIdx - 2)) >= inOpen((BodyLongTrailingIdx - 2)))) - inLow((BodyLongTrailingIdx - 2)))), real(0,  &
         dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
         (TA_RangeType_RealBody == TA_RangeType_RealBody))
      NearPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
         merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow  &
         == TA_RangeType_RealBody))
      NearPeriodTotalTrailRange2 = merge(abs((inClose((NearTrailingIdx - 2)) - inOpen((NearTrailingIdx - 2)))),  &
         merge((inHigh((NearTrailingIdx - 2)) - inLow((NearTrailingIdx - 2))), merge(((inHigh((NearTrailingIdx - 2)) -  &
         merge(inClose((NearTrailingIdx - 2)), inOpen((NearTrailingIdx - 2)), (inClose((NearTrailingIdx - 2)) >=  &
         inOpen((NearTrailingIdx - 2))))) + (merge(inOpen((NearTrailingIdx - 2)), inClose((NearTrailingIdx - 2)),  &
         (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2)))) - inLow((NearTrailingIdx - 2)))), real(0, dp),  &
         (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow  &
         == TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (inClose((i - 2)) >= inOpen((i - 2)))) + merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1))))) + merge(1, &
            0, (inClose(i) >= inOpen(i)))) == 3) then
            outInteger(outIdx) = iand((-100), (-merge(1, 0, (((((((((inClose(i) > inClose((i - 1))) .and. (inClose((i - 1)) >  &
               inClose((i - 2)))) .and. (abs((inClose((i - 2)) - inOpen((i - 2)))) > ((BodyLong_factor *  &
               merge((BodyLongPeriodTotal(2) / BodyLong_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and. (abs((inClose((i - 1)) - inOpen((i  &
               - 1)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal(1) / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) -  &
               inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)),  &
               inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i -  &
               1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
               (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)),  &
               (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and.  &
               ((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) <  &
               ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal / ShadowVeryShort_avgPeriod), merge(abs((inClose((i -  &
               1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i -  &
               1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
               TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows))))) .and. (inOpen((i - 1)) > inOpen((i - 2)))) .and. (inOpen((i - 1)) <= (inClose((i - 2)) +  &
               ((Near_factor * merge((NearPeriodTotal(2) / Near_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. (abs((inClose(i) - inOpen(i))) <  &
               ((BodyShort_factor * merge((BodyShortPeriodTotal / BodyShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
               TA_RangeType_RealBody)), (BodyShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows))))) .and. (inOpen(i) >= ((inClose((i - 1)) - abs((inClose(i) - inOpen(i)))) - ((Near_factor  &
               * merge((NearPeriodTotal(1) / Near_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
               1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
               inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
               1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         BodyLongPeriodTotalTrailRange1 = merge(abs((inClose((BodyLongTrailingIdx - 1)) - inOpen((BodyLongTrailingIdx - 1)))),  &
            merge((inHigh((BodyLongTrailingIdx - 1)) - inLow((BodyLongTrailingIdx - 1))), merge(((inHigh((BodyLongTrailingIdx -  &
            1)) - merge(inClose((BodyLongTrailingIdx - 1)), inOpen((BodyLongTrailingIdx - 1)), (inClose((BodyLongTrailingIdx -  &
            1)) >= inOpen((BodyLongTrailingIdx - 1))))) + (merge(inOpen((BodyLongTrailingIdx - 1)), inClose((BodyLongTrailingIdx  &
            - 1)), (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1)))) - inLow((BodyLongTrailingIdx -  &
            1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         BodyLongPeriodTotal(2) = BodyLongPeriodTotal(2) + (BodyLongPeriodTotalRange2 - BodyLongPeriodTotalTrailRange2)
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + (BodyLongPeriodTotalRange1 - BodyLongPeriodTotalTrailRange1)
         BodyLongPeriodTotalRange2 = BodyLongPeriodTotalRange1
         BodyLongPeriodTotalTrailRange2 = BodyLongPeriodTotalTrailRange1
         NearPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         NearPeriodTotalTrailRange1 = merge(abs((inClose((NearTrailingIdx - 1)) - inOpen((NearTrailingIdx - 1)))),  &
            merge((inHigh((NearTrailingIdx - 1)) - inLow((NearTrailingIdx - 1))), merge(((inHigh((NearTrailingIdx - 1)) -  &
            merge(inClose((NearTrailingIdx - 1)), inOpen((NearTrailingIdx - 1)), (inClose((NearTrailingIdx - 1)) >=  &
            inOpen((NearTrailingIdx - 1))))) + (merge(inOpen((NearTrailingIdx - 1)), inClose((NearTrailingIdx - 1)),  &
            (inClose((NearTrailingIdx - 1)) >= inOpen((NearTrailingIdx - 1)))) - inLow((NearTrailingIdx - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         NearPeriodTotal(2) = NearPeriodTotal(2) + (NearPeriodTotalRange2 - NearPeriodTotalTrailRange2)
         NearPeriodTotal(1) = NearPeriodTotal(1) + (NearPeriodTotalRange1 - NearPeriodTotalTrailRange1)
         NearPeriodTotalRange2 = NearPeriodTotalRange1
         NearPeriodTotalTrailRange2 = NearPeriodTotalTrailRange1
         BodyShortPeriodTotal = BodyShortPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyShortTrailingIdx) - inOpen(BodyShortTrailingIdx))), merge((inHigh(BodyShortTrailingIdx) -  &
            inLow(BodyShortTrailingIdx)), merge(((inHigh(BodyShortTrailingIdx) - merge(inClose(BodyShortTrailingIdx),  &
            inOpen(BodyShortTrailingIdx), (inClose(BodyShortTrailingIdx) >= inOpen(BodyShortTrailingIdx)))) +  &
            (merge(inOpen(BodyShortTrailingIdx), inClose(BodyShortTrailingIdx), (inClose(BodyShortTrailingIdx) >=  &
            inOpen(BodyShortTrailingIdx))) - inLow(BodyShortTrailingIdx))), real(0, dp), (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
            TA_RangeType_RealBody)))
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)) -  &
            merge(abs((inClose((ShadowVeryShortTrailingIdx - 1)) - inOpen((ShadowVeryShortTrailingIdx - 1)))),  &
            merge((inHigh((ShadowVeryShortTrailingIdx - 1)) - inLow((ShadowVeryShortTrailingIdx - 1))),  &
            merge(((inHigh((ShadowVeryShortTrailingIdx - 1)) - merge(inClose((ShadowVeryShortTrailingIdx - 1)),  &
            inOpen((ShadowVeryShortTrailingIdx - 1)), (inClose((ShadowVeryShortTrailingIdx - 1)) >=  &
            inOpen((ShadowVeryShortTrailingIdx - 1))))) + (merge(inOpen((ShadowVeryShortTrailingIdx - 1)),  &
            inClose((ShadowVeryShortTrailingIdx - 1)), (inClose((ShadowVeryShortTrailingIdx - 1)) >=  &
            inOpen((ShadowVeryShortTrailingIdx - 1)))) - inLow((ShadowVeryShortTrailingIdx - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         BodyShortTrailingIdx = BodyShortTrailingIdx + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyLongPeriodTotal(2) = 0
      BodyLongPeriodTotal(1) = 0
      BodyLongPeriodTotal(0) = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      BodyShortPeriodTotal = 0
      BodyShortTrailingIdx = startIdx - BodyShort_avgPeriod
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      NearPeriodTotal(2) = 0
      NearPeriodTotal(1) = 0
      NearPeriodTotal(0) = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal(2) = BodyLongPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
            2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
            inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
            2)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody))
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
            1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
            inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
            1)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyShortTrailingIdx
      do while (i < startIdx)
         BodyShortPeriodTotal = BodyShortPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)),  &
            (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
            (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal(2) = NearPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody))
         NearPeriodTotal(1) = NearPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      BodyLongPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
         merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
         TA_RangeType_RealBody))
      BodyLongPeriodTotalTrailRange2 = merge(abs((inClose((BodyLongTrailingIdx - 2)) - inOpen((BodyLongTrailingIdx - 2)))),  &
         merge((inHigh((BodyLongTrailingIdx - 2)) - inLow((BodyLongTrailingIdx - 2))), merge(((inHigh((BodyLongTrailingIdx - 2))  &
         - merge(inClose((BodyLongTrailingIdx - 2)), inOpen((BodyLongTrailingIdx - 2)), (inClose((BodyLongTrailingIdx - 2)) >=  &
         inOpen((BodyLongTrailingIdx - 2))))) + (merge(inOpen((BodyLongTrailingIdx - 2)), inClose((BodyLongTrailingIdx - 2)),  &
         (inClose((BodyLongTrailingIdx - 2)) >= inOpen((BodyLongTrailingIdx - 2)))) - inLow((BodyLongTrailingIdx - 2)))), real(0,  &
         dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType  &
         == TA_RangeType_RealBody))
      NearPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
         merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
         TA_RangeType_RealBody))
      NearPeriodTotalTrailRange2 = merge(abs((inClose((NearTrailingIdx - 2)) - inOpen((NearTrailingIdx - 2)))),  &
         merge((inHigh((NearTrailingIdx - 2)) - inLow((NearTrailingIdx - 2))), merge(((inHigh((NearTrailingIdx - 2)) -  &
         merge(inClose((NearTrailingIdx - 2)), inOpen((NearTrailingIdx - 2)), (inClose((NearTrailingIdx - 2)) >=  &
         inOpen((NearTrailingIdx - 2))))) + (merge(inOpen((NearTrailingIdx - 2)), inClose((NearTrailingIdx - 2)),  &
         (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2)))) - inLow((NearTrailingIdx - 2)))), real(0, dp),  &
         (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
         TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (inClose((i - 2)) >= inOpen((i - 2)))) + merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1))))) + merge(1, &
            0, (inClose(i) >= inOpen(i)))) == 3) then
            outInteger(outIdx) = iand((-100), (-merge(1, 0, (((((((((inClose(i) > inClose((i - 1))) .and. (inClose((i - 1)) >  &
               inClose((i - 2)))) .and. (abs((inClose((i - 2)) - inOpen((i - 2)))) > ((BodyLong_factor *  &
               merge((BodyLongPeriodTotal(2) / BodyLong_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType ==  &
               TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (BodyLong_rangeType == TA_RangeType_Shadows))))) .and. (abs((inClose((i - 1)) - inOpen((i -  &
               1)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal(1) / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) -  &
               inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)),  &
               inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i -  &
               1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)),  &
               (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)), (BodyLong_avgPeriod  &
               /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType == TA_RangeType_Shadows))))) .and. ((inHigh((i - 1)) -  &
               merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody)),  &
               (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowVeryShort_rangeType ==  &
               TA_RangeType_Shadows))))) .and. (inOpen((i - 1)) > inOpen((i - 2)))) .and. (inOpen((i - 1)) <= (inClose((i - 2)) +  &
               ((Near_factor * merge((NearPeriodTotal(2) / Near_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType ==  &
               TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (Near_rangeType == TA_RangeType_Shadows)))))) .and. (abs((inClose(i) - inOpen(i))) < ((BodyShort_factor *  &
               merge((BodyShortPeriodTotal / BodyShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
               inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
               inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)),  &
               (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType == TA_RangeType_RealBody)),  &
               (BodyShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyShort_rangeType == TA_RangeType_Shadows))))) .and.  &
               (inOpen(i) >= ((inClose((i - 1)) - abs((inClose(i) - inOpen(i)))) - ((Near_factor * merge((NearPeriodTotal(1) /  &
               Near_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
               merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
               (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
               TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType ==  &
               TA_RangeType_Shadows)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
            TA_RangeType_RealBody))
         BodyLongPeriodTotalTrailRange1 = merge(abs((inClose((BodyLongTrailingIdx - 1)) - inOpen((BodyLongTrailingIdx - 1)))),  &
            merge((inHigh((BodyLongTrailingIdx - 1)) - inLow((BodyLongTrailingIdx - 1))), merge(((inHigh((BodyLongTrailingIdx -  &
            1)) - merge(inClose((BodyLongTrailingIdx - 1)), inOpen((BodyLongTrailingIdx - 1)), (inClose((BodyLongTrailingIdx -  &
            1)) >= inOpen((BodyLongTrailingIdx - 1))))) + (merge(inOpen((BodyLongTrailingIdx - 1)), inClose((BodyLongTrailingIdx  &
            - 1)), (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1)))) - inLow((BodyLongTrailingIdx -  &
            1)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody))
         BodyLongPeriodTotal(2) = BodyLongPeriodTotal(2) + (BodyLongPeriodTotalRange2 - BodyLongPeriodTotalTrailRange2)
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + (BodyLongPeriodTotalRange1 - BodyLongPeriodTotalTrailRange1)
         BodyLongPeriodTotalRange2 = BodyLongPeriodTotalRange1
         BodyLongPeriodTotalTrailRange2 = BodyLongPeriodTotalTrailRange1
         NearPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody))
         NearPeriodTotalTrailRange1 = merge(abs((inClose((NearTrailingIdx - 1)) - inOpen((NearTrailingIdx - 1)))),  &
            merge((inHigh((NearTrailingIdx - 1)) - inLow((NearTrailingIdx - 1))), merge(((inHigh((NearTrailingIdx - 1)) -  &
            merge(inClose((NearTrailingIdx - 1)), inOpen((NearTrailingIdx - 1)), (inClose((NearTrailingIdx - 1)) >=  &
            inOpen((NearTrailingIdx - 1))))) + (merge(inOpen((NearTrailingIdx - 1)), inClose((NearTrailingIdx - 1)),  &
            (inClose((NearTrailingIdx - 1)) >= inOpen((NearTrailingIdx - 1)))) - inLow((NearTrailingIdx - 1)))), real(0, dp),  &
            (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody))
         NearPeriodTotal(2) = NearPeriodTotal(2) + (NearPeriodTotalRange2 - NearPeriodTotalTrailRange2)
         NearPeriodTotal(1) = NearPeriodTotal(1) + (NearPeriodTotalRange1 - NearPeriodTotalTrailRange1)
         NearPeriodTotalRange2 = NearPeriodTotalRange1
         NearPeriodTotalTrailRange2 = NearPeriodTotalTrailRange1
         BodyShortPeriodTotal = BodyShortPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)),  &
            (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyShortTrailingIdx) - inOpen(BodyShortTrailingIdx))), merge((inHigh(BodyShortTrailingIdx) -  &
            inLow(BodyShortTrailingIdx)), merge(((inHigh(BodyShortTrailingIdx) - merge(inClose(BodyShortTrailingIdx),  &
            inOpen(BodyShortTrailingIdx), (inClose(BodyShortTrailingIdx) >= inOpen(BodyShortTrailingIdx)))) +  &
            (merge(inOpen(BodyShortTrailingIdx), inClose(BodyShortTrailingIdx), (inClose(BodyShortTrailingIdx) >=  &
            inOpen(BodyShortTrailingIdx))) - inLow(BodyShortTrailingIdx))), real(0, dp), (BodyShort_rangeType ==  &
            TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType ==  &
            TA_RangeType_RealBody)))
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
            (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody)) -  &
            merge(abs((inClose((ShadowVeryShortTrailingIdx - 1)) - inOpen((ShadowVeryShortTrailingIdx - 1)))),  &
            merge((inHigh((ShadowVeryShortTrailingIdx - 1)) - inLow((ShadowVeryShortTrailingIdx - 1))),  &
            merge(((inHigh((ShadowVeryShortTrailingIdx - 1)) - merge(inClose((ShadowVeryShortTrailingIdx - 1)),  &
            inOpen((ShadowVeryShortTrailingIdx - 1)), (inClose((ShadowVeryShortTrailingIdx - 1)) >=  &
            inOpen((ShadowVeryShortTrailingIdx - 1))))) + (merge(inOpen((ShadowVeryShortTrailingIdx - 1)),  &
            inClose((ShadowVeryShortTrailingIdx - 1)), (inClose((ShadowVeryShortTrailingIdx - 1)) >=  &
            inOpen((ShadowVeryShortTrailingIdx - 1)))) - inLow((ShadowVeryShortTrailingIdx - 1)))), real(0, dp),  &
            (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
            (ShadowVeryShort_rangeType == TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         BodyShortTrailingIdx = BodyShortTrailingIdx + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLSTALLEDPATTERN

end module ta_func_cdlstalledpattern
