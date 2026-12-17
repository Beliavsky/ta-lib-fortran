!> Three Advancing White Soldiers (Pattern Recognition): TA-Lib's TA_CDL3WHITESOLDIERS,
!> translated from its C source (src/ta_func/ta_CDL3WHITESOLDIERS.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdl3whitesoldiers
use ta_common
use ta_defs
implicit none
private
public :: TA_CDL3WHITESOLDIERS_Lookback, TA_CDL3WHITESOLDIERS

contains

integer function TA_CDL3WHITESOLDIERS_Lookback() result(ta_ret)
   integer :: BodyShort_avgPeriod
   integer :: Far_avgPeriod
   integer :: Near_avgPeriod
   integer :: ShadowVeryShort_avgPeriod
   ta_ret = 0
   BodyShort_avgPeriod = TA_Globals%candleSettings(TA_BodyShort)%avgPeriod
   Far_avgPeriod = TA_Globals%candleSettings(TA_Far)%avgPeriod
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   ShadowVeryShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryShort)%avgPeriod
   ta_ret = merge(merge(ShadowVeryShort_avgPeriod, BodyShort_avgPeriod, (ShadowVeryShort_avgPeriod > BodyShort_avgPeriod)),  &
      merge(Far_avgPeriod, Near_avgPeriod, (Far_avgPeriod > Near_avgPeriod)), (merge(ShadowVeryShort_avgPeriod,  &
      BodyShort_avgPeriod, (ShadowVeryShort_avgPeriod > BodyShort_avgPeriod)) > merge(Far_avgPeriod, Near_avgPeriod,  &
      (Far_avgPeriod > Near_avgPeriod)))) + 2
   return
end function TA_CDL3WHITESOLDIERS_Lookback

integer function TA_CDL3WHITESOLDIERS(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: ShadowVeryShortPeriodTotal(0:3 - 1)
   real(dp) :: NearPeriodTotal(0:3 - 1)
   real(dp) :: FarPeriodTotal(0:3 - 1)
   real(dp) :: ShadowVeryShortPeriodTotalRange0
   real(dp) :: ShadowVeryShortPeriodTotalTrailRange0
   real(dp) :: ShadowVeryShortPeriodTotalRange1
   real(dp) :: ShadowVeryShortPeriodTotalTrailRange1
   real(dp) :: ShadowVeryShortPeriodTotalRange2
   real(dp) :: ShadowVeryShortPeriodTotalTrailRange2
   real(dp) :: FarPeriodTotalRange1
   real(dp) :: FarPeriodTotalTrailRange1
   real(dp) :: FarPeriodTotalRange2
   real(dp) :: FarPeriodTotalTrailRange2
   real(dp) :: NearPeriodTotalRange1
   real(dp) :: NearPeriodTotalTrailRange1
   real(dp) :: NearPeriodTotalRange2
   real(dp) :: NearPeriodTotalTrailRange2
   real(dp) :: BodyShortPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: ShadowVeryShortTrailingIdx
   integer :: NearTrailingIdx
   integer :: FarTrailingIdx
   integer :: BodyShortTrailingIdx
   integer :: lookbackTotal
   integer :: BodyShort_rangeType
   integer :: BodyShort_avgPeriod
   real(dp) :: BodyShort_factor
   integer :: Far_rangeType
   integer :: Far_avgPeriod
   real(dp) :: Far_factor
   integer :: Near_rangeType
   integer :: Near_avgPeriod
   real(dp) :: Near_factor
   integer :: ShadowVeryShort_rangeType
   integer :: ShadowVeryShort_avgPeriod
   real(dp) :: ShadowVeryShort_factor
   ta_ret = 0
   BodyShort_rangeType = TA_Globals%candleSettings(TA_BodyShort)%rangeType
   BodyShort_avgPeriod = TA_Globals%candleSettings(TA_BodyShort)%avgPeriod
   BodyShort_factor = TA_Globals%candleSettings(TA_BodyShort)%factor
   Far_rangeType = TA_Globals%candleSettings(TA_Far)%rangeType
   Far_avgPeriod = TA_Globals%candleSettings(TA_Far)%avgPeriod
   Far_factor = TA_Globals%candleSettings(TA_Far)%factor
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
   lookbackTotal = TA_CDL3WHITESOLDIERS_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if ((((BodyShort_rangeType == TA_RangeType_RealBody) .and. (Far_rangeType == TA_RangeType_HighLow)) .and. (Near_rangeType ==  &
      TA_RangeType_HighLow)) .and. (ShadowVeryShort_rangeType == TA_RangeType_HighLow)) then
      ShadowVeryShortPeriodTotal(2) = 0
      ShadowVeryShortPeriodTotal(1) = 0
      ShadowVeryShortPeriodTotal(0) = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      NearPeriodTotal(2) = 0
      NearPeriodTotal(1) = 0
      NearPeriodTotal(0) = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      FarPeriodTotal(2) = 0
      FarPeriodTotal(1) = 0
      FarPeriodTotal(0) = 0
      FarTrailingIdx = startIdx - Far_avgPeriod
      BodyShortPeriodTotal = 0
      BodyShortTrailingIdx = startIdx - BodyShort_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal(2) = ShadowVeryShortPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
            merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
            (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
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
      i = FarTrailingIdx
      do while (i < startIdx)
         FarPeriodTotal(2) = FarPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         FarPeriodTotal(1) = FarPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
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
      i = startIdx
      outIdx = 0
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
      ShadowVeryShortPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i -  &
         2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow  &
         == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalTrailRange2 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 2)) -  &
         inOpen((ShadowVeryShortTrailingIdx - 2)))), merge((inHigh((ShadowVeryShortTrailingIdx - 2)) -  &
         inLow((ShadowVeryShortTrailingIdx - 2))), merge(((inHigh((ShadowVeryShortTrailingIdx - 2)) -  &
         merge(inClose((ShadowVeryShortTrailingIdx - 2)), inOpen((ShadowVeryShortTrailingIdx - 2)),  &
         (inClose((ShadowVeryShortTrailingIdx - 2)) >= inOpen((ShadowVeryShortTrailingIdx - 2))))) +  &
         (merge(inOpen((ShadowVeryShortTrailingIdx - 2)), inClose((ShadowVeryShortTrailingIdx - 2)),  &
         (inClose((ShadowVeryShortTrailingIdx - 2)) >= inOpen((ShadowVeryShortTrailingIdx - 2)))) -  &
         inLow((ShadowVeryShortTrailingIdx - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
         (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
      FarPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
         merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow  &
         == TA_RangeType_RealBody))
      FarPeriodTotalTrailRange2 = merge(abs((inClose((FarTrailingIdx - 2)) - inOpen((FarTrailingIdx - 2)))),  &
         merge((inHigh((FarTrailingIdx - 2)) - inLow((FarTrailingIdx - 2))), merge(((inHigh((FarTrailingIdx - 2)) -  &
         merge(inClose((FarTrailingIdx - 2)), inOpen((FarTrailingIdx - 2)), (inClose((FarTrailingIdx - 2)) >=  &
         inOpen((FarTrailingIdx - 2))))) + (merge(inOpen((FarTrailingIdx - 2)), inClose((FarTrailingIdx - 2)),  &
         (inClose((FarTrailingIdx - 2)) >= inOpen((FarTrailingIdx - 2)))) - inLow((FarTrailingIdx - 2)))), real(0, dp),  &
         (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow  &
         == TA_RangeType_RealBody))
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
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((((((((((((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(2) /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i -  &
               2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)))) .and. ((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i -  &
               1)), (inClose((i - 1)) >= inOpen((i - 1))))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(1) /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
               1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
               (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. ((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >=  &
               inOpen(i)))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(0) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), &
               (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. (inClose(i) > inClose((i - 1)))) .and. (inClose((i - 1))  &
               > inClose((i - 2)))) .and. (inOpen((i - 1)) > inOpen((i - 2)))) .and. (inOpen((i - 1)) <= (inClose((i - 2)) +  &
               ((Near_factor * merge((NearPeriodTotal(2) / Near_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. (inOpen(i) > inOpen((i - 1))))  &
               .and. (inOpen(i) <= (inClose((i - 1)) + ((Near_factor * merge((NearPeriodTotal(1) / Near_avgPeriod),  &
               merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1))  &
               - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)),  &
               inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
               TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)))))) .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) > (abs((inClose((i - 2)) - inOpen((i -  &
               2)))) - ((Far_factor * merge((FarPeriodTotal(2) / Far_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Far_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. (abs((inClose(i) - inOpen(i))) >  &
               (abs((inClose((i - 1)) - inOpen((i - 1)))) - ((Far_factor * merge((FarPeriodTotal(1) / Far_avgPeriod),  &
               merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1))  &
               - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)),  &
               inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
               TA_RangeType_RealBody)), (Far_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)))))) .and. (abs((inClose(i) - inOpen(i))) > ((BodyShort_factor * merge((BodyShortPeriodTotal  &
               / BodyShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
               merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
               TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyShort_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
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
         ShadowVeryShortPeriodTotal(2) = ShadowVeryShortPeriodTotal(2) + (ShadowVeryShortPeriodTotalRange2 -  &
            ShadowVeryShortPeriodTotalTrailRange2)
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + (ShadowVeryShortPeriodTotalRange1 -  &
            ShadowVeryShortPeriodTotalTrailRange1)
         ShadowVeryShortPeriodTotal(0) = ShadowVeryShortPeriodTotal(0) + (ShadowVeryShortPeriodTotalRange0 -  &
            ShadowVeryShortPeriodTotalTrailRange0)
         ShadowVeryShortPeriodTotalRange2 = ShadowVeryShortPeriodTotalRange1
         ShadowVeryShortPeriodTotalTrailRange2 = ShadowVeryShortPeriodTotalTrailRange1
         ShadowVeryShortPeriodTotalRange1 = ShadowVeryShortPeriodTotalRange0
         ShadowVeryShortPeriodTotalTrailRange1 = ShadowVeryShortPeriodTotalTrailRange0
         FarPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         FarPeriodTotalTrailRange1 = merge(abs((inClose((FarTrailingIdx - 1)) - inOpen((FarTrailingIdx - 1)))),  &
            merge((inHigh((FarTrailingIdx - 1)) - inLow((FarTrailingIdx - 1))), merge(((inHigh((FarTrailingIdx - 1)) -  &
            merge(inClose((FarTrailingIdx - 1)), inOpen((FarTrailingIdx - 1)), (inClose((FarTrailingIdx - 1)) >=  &
            inOpen((FarTrailingIdx - 1))))) + (merge(inOpen((FarTrailingIdx - 1)), inClose((FarTrailingIdx - 1)),  &
            (inClose((FarTrailingIdx - 1)) >= inOpen((FarTrailingIdx - 1)))) - inLow((FarTrailingIdx - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         FarPeriodTotal(2) = FarPeriodTotal(2) + (FarPeriodTotalRange2 - FarPeriodTotalTrailRange2)
         FarPeriodTotal(1) = FarPeriodTotal(1) + (FarPeriodTotalRange1 - FarPeriodTotalTrailRange1)
         FarPeriodTotalRange2 = FarPeriodTotalRange1
         FarPeriodTotalTrailRange2 = FarPeriodTotalTrailRange1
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
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         NearTrailingIdx = NearTrailingIdx + 1
         FarTrailingIdx = FarTrailingIdx + 1
         BodyShortTrailingIdx = BodyShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      ShadowVeryShortPeriodTotal(2) = 0
      ShadowVeryShortPeriodTotal(1) = 0
      ShadowVeryShortPeriodTotal(0) = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      NearPeriodTotal(2) = 0
      NearPeriodTotal(1) = 0
      NearPeriodTotal(0) = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      FarPeriodTotal(2) = 0
      FarPeriodTotal(1) = 0
      FarPeriodTotal(0) = 0
      FarTrailingIdx = startIdx - Far_avgPeriod
      BodyShortPeriodTotal = 0
      BodyShortTrailingIdx = startIdx - BodyShort_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal(2) = ShadowVeryShortPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
            merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
            (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2)))) - inLow((i - 2)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
            (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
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
      i = FarTrailingIdx
      do while (i < startIdx)
         FarPeriodTotal(2) = FarPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (Far_rangeType == TA_RangeType_Shadows)), (Far_rangeType == TA_RangeType_HighLow)), (Far_rangeType ==  &
            TA_RangeType_RealBody))
         FarPeriodTotal(1) = FarPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (Far_rangeType == TA_RangeType_Shadows)), (Far_rangeType == TA_RangeType_HighLow)), (Far_rangeType ==  &
            TA_RangeType_RealBody))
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
      i = startIdx
      outIdx = 0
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
      ShadowVeryShortPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i -  &
         2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
         (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalTrailRange2 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 2)) -  &
         inOpen((ShadowVeryShortTrailingIdx - 2)))), merge((inHigh((ShadowVeryShortTrailingIdx - 2)) -  &
         inLow((ShadowVeryShortTrailingIdx - 2))), merge(((inHigh((ShadowVeryShortTrailingIdx - 2)) -  &
         merge(inClose((ShadowVeryShortTrailingIdx - 2)), inOpen((ShadowVeryShortTrailingIdx - 2)),  &
         (inClose((ShadowVeryShortTrailingIdx - 2)) >= inOpen((ShadowVeryShortTrailingIdx - 2))))) +  &
         (merge(inOpen((ShadowVeryShortTrailingIdx - 2)), inClose((ShadowVeryShortTrailingIdx - 2)),  &
         (inClose((ShadowVeryShortTrailingIdx - 2)) >= inOpen((ShadowVeryShortTrailingIdx - 2)))) -  &
         inLow((ShadowVeryShortTrailingIdx - 2)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
         (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
      FarPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
         merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (Far_rangeType == TA_RangeType_Shadows)), (Far_rangeType == TA_RangeType_HighLow)), (Far_rangeType ==  &
         TA_RangeType_RealBody))
      FarPeriodTotalTrailRange2 = merge(abs((inClose((FarTrailingIdx - 2)) - inOpen((FarTrailingIdx - 2)))),  &
         merge((inHigh((FarTrailingIdx - 2)) - inLow((FarTrailingIdx - 2))), merge(((inHigh((FarTrailingIdx - 2)) -  &
         merge(inClose((FarTrailingIdx - 2)), inOpen((FarTrailingIdx - 2)), (inClose((FarTrailingIdx - 2)) >=  &
         inOpen((FarTrailingIdx - 2))))) + (merge(inOpen((FarTrailingIdx - 2)), inClose((FarTrailingIdx - 2)),  &
         (inClose((FarTrailingIdx - 2)) >= inOpen((FarTrailingIdx - 2)))) - inLow((FarTrailingIdx - 2)))), real(0, dp),  &
         (Far_rangeType == TA_RangeType_Shadows)), (Far_rangeType == TA_RangeType_HighLow)), (Far_rangeType ==  &
         TA_RangeType_RealBody))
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
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((((((((((((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(2) /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i -  &
               2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
               (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows)))) .and. ((inHigh((i - 1)) - merge(inClose((i - 1)),  &
               inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(1) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody)),  &
               (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowVeryShort_rangeType ==  &
               TA_RangeType_Shadows))))) .and. ((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) <  &
               ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(0) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), &
               (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows))))) .and. (inClose(i) > inClose((i - 1)))) .and.  &
               (inClose((i - 1)) > inClose((i - 2)))) .and. (inOpen((i - 1)) > inOpen((i - 2)))) .and. (inOpen((i - 1)) <=  &
               (inClose((i - 2)) + ((Near_factor * merge((NearPeriodTotal(2) / Near_avgPeriod), merge(abs((inClose((i - 2)) -  &
               inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)),  &
               inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i -  &
               2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)),  &
               (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /=  &
               0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType == TA_RangeType_Shadows)))))) .and. (inOpen(i) > inOpen((i -  &
               1)))) .and. (inOpen(i) <= (inClose((i - 1)) + ((Near_factor * merge((NearPeriodTotal(1) / Near_avgPeriod),  &
               merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1))  &
               - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)),  &
               inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (Near_rangeType ==  &
               TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)),  &
               (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType == TA_RangeType_Shadows)))))) .and.  &
               (abs((inClose((i - 1)) - inOpen((i - 1)))) > (abs((inClose((i - 2)) - inOpen((i - 2)))) - ((Far_factor *  &
               merge((FarPeriodTotal(2) / Far_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2))  &
               - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
               2)))), real(0, dp), (Far_rangeType == TA_RangeType_Shadows)), (Far_rangeType == TA_RangeType_HighLow)),  &
               (Far_rangeType == TA_RangeType_RealBody)), (Far_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Far_rangeType ==  &
               TA_RangeType_Shadows)))))) .and. (abs((inClose(i) - inOpen(i))) > (abs((inClose((i - 1)) - inOpen((i - 1)))) -  &
               ((Far_factor * merge((FarPeriodTotal(1) / Far_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (Far_rangeType == TA_RangeType_Shadows)), (Far_rangeType ==  &
               TA_RangeType_HighLow)), (Far_rangeType == TA_RangeType_RealBody)), (Far_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (Far_rangeType == TA_RangeType_Shadows)))))) .and. (abs((inClose(i) - inOpen(i))) > ((BodyShort_factor *  &
               merge((BodyShortPeriodTotal / BodyShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
               inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
               inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)),  &
               (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType == TA_RangeType_RealBody)),  &
               (BodyShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyShort_rangeType == TA_RangeType_Shadows))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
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
         ShadowVeryShortPeriodTotal(2) = ShadowVeryShortPeriodTotal(2) + (ShadowVeryShortPeriodTotalRange2 -  &
            ShadowVeryShortPeriodTotalTrailRange2)
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + (ShadowVeryShortPeriodTotalRange1 -  &
            ShadowVeryShortPeriodTotalTrailRange1)
         ShadowVeryShortPeriodTotal(0) = ShadowVeryShortPeriodTotal(0) + (ShadowVeryShortPeriodTotalRange0 -  &
            ShadowVeryShortPeriodTotalTrailRange0)
         ShadowVeryShortPeriodTotalRange2 = ShadowVeryShortPeriodTotalRange1
         ShadowVeryShortPeriodTotalTrailRange2 = ShadowVeryShortPeriodTotalTrailRange1
         ShadowVeryShortPeriodTotalRange1 = ShadowVeryShortPeriodTotalRange0
         ShadowVeryShortPeriodTotalTrailRange1 = ShadowVeryShortPeriodTotalTrailRange0
         FarPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (Far_rangeType == TA_RangeType_Shadows)), (Far_rangeType == TA_RangeType_HighLow)), (Far_rangeType ==  &
            TA_RangeType_RealBody))
         FarPeriodTotalTrailRange1 = merge(abs((inClose((FarTrailingIdx - 1)) - inOpen((FarTrailingIdx - 1)))),  &
            merge((inHigh((FarTrailingIdx - 1)) - inLow((FarTrailingIdx - 1))), merge(((inHigh((FarTrailingIdx - 1)) -  &
            merge(inClose((FarTrailingIdx - 1)), inOpen((FarTrailingIdx - 1)), (inClose((FarTrailingIdx - 1)) >=  &
            inOpen((FarTrailingIdx - 1))))) + (merge(inOpen((FarTrailingIdx - 1)), inClose((FarTrailingIdx - 1)),  &
            (inClose((FarTrailingIdx - 1)) >= inOpen((FarTrailingIdx - 1)))) - inLow((FarTrailingIdx - 1)))), real(0, dp),  &
            (Far_rangeType == TA_RangeType_Shadows)), (Far_rangeType == TA_RangeType_HighLow)), (Far_rangeType ==  &
            TA_RangeType_RealBody))
         FarPeriodTotal(2) = FarPeriodTotal(2) + (FarPeriodTotalRange2 - FarPeriodTotalTrailRange2)
         FarPeriodTotal(1) = FarPeriodTotal(1) + (FarPeriodTotalRange1 - FarPeriodTotalTrailRange1)
         FarPeriodTotalRange2 = FarPeriodTotalRange1
         FarPeriodTotalTrailRange2 = FarPeriodTotalTrailRange1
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
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         NearTrailingIdx = NearTrailingIdx + 1
         FarTrailingIdx = FarTrailingIdx + 1
         BodyShortTrailingIdx = BodyShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDL3WHITESOLDIERS

end module ta_func_cdl3whitesoldiers
