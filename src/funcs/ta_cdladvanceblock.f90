!> Advance Block (Pattern Recognition): TA-Lib's TA_CDLADVANCEBLOCK,
!> translated from its C source (src/ta_func/ta_CDLADVANCEBLOCK.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdladvanceblock
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLADVANCEBLOCK_Lookback, TA_CDLADVANCEBLOCK

contains

integer function TA_CDLADVANCEBLOCK_Lookback() result(ta_ret)
   integer :: BodyLong_avgPeriod
   integer :: Far_avgPeriod
   integer :: Near_avgPeriod
   integer :: ShadowLong_avgPeriod
   integer :: ShadowShort_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   Far_avgPeriod = TA_Globals%candleSettings(TA_Far)%avgPeriod
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   ShadowLong_avgPeriod = TA_Globals%candleSettings(TA_ShadowLong)%avgPeriod
   ShadowShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowShort)%avgPeriod
   ta_ret = merge(merge(merge(ShadowLong_avgPeriod, ShadowShort_avgPeriod, (ShadowLong_avgPeriod > ShadowShort_avgPeriod)),  &
      merge(Far_avgPeriod, Near_avgPeriod, (Far_avgPeriod > Near_avgPeriod)), (merge(ShadowLong_avgPeriod, ShadowShort_avgPeriod,  &
      (ShadowLong_avgPeriod > ShadowShort_avgPeriod)) > merge(Far_avgPeriod, Near_avgPeriod, (Far_avgPeriod > Near_avgPeriod)))),  &
      BodyLong_avgPeriod, (merge(merge(ShadowLong_avgPeriod, ShadowShort_avgPeriod, (ShadowLong_avgPeriod >  &
      ShadowShort_avgPeriod)), merge(Far_avgPeriod, Near_avgPeriod, (Far_avgPeriod > Near_avgPeriod)),  &
      (merge(ShadowLong_avgPeriod, ShadowShort_avgPeriod, (ShadowLong_avgPeriod > ShadowShort_avgPeriod)) > merge(Far_avgPeriod,  &
      Near_avgPeriod, (Far_avgPeriod > Near_avgPeriod)))) > BodyLong_avgPeriod)) + 2
   return
end function TA_CDLADVANCEBLOCK_Lookback

integer function TA_CDLADVANCEBLOCK(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: ShadowShortPeriodTotal(0:3 - 1)
   real(dp) :: ShadowLongPeriodTotal(0:2 - 1)
   real(dp) :: NearPeriodTotal(0:3 - 1)
   real(dp) :: FarPeriodTotal(0:3 - 1)
   real(dp) :: ShadowShortPeriodTotalRange0
   real(dp) :: ShadowShortPeriodTotalTrailRange0
   real(dp) :: ShadowShortPeriodTotalRange1
   real(dp) :: ShadowShortPeriodTotalTrailRange1
   real(dp) :: ShadowShortPeriodTotalRange2
   real(dp) :: ShadowShortPeriodTotalTrailRange2
   real(dp) :: ShadowLongPeriodTotalRange0
   real(dp) :: ShadowLongPeriodTotalTrailRange0
   real(dp) :: ShadowLongPeriodTotalRange1
   real(dp) :: ShadowLongPeriodTotalTrailRange1
   real(dp) :: FarPeriodTotalRange1
   real(dp) :: FarPeriodTotalTrailRange1
   real(dp) :: FarPeriodTotalRange2
   real(dp) :: FarPeriodTotalTrailRange2
   real(dp) :: NearPeriodTotalRange1
   real(dp) :: NearPeriodTotalTrailRange1
   real(dp) :: NearPeriodTotalRange2
   real(dp) :: NearPeriodTotalTrailRange2
   real(dp) :: BodyLongPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: BodyLongTrailingIdx
   integer :: ShadowShortTrailingIdx
   integer :: ShadowLongTrailingIdx
   integer :: NearTrailingIdx
   integer :: FarTrailingIdx
   integer :: lookbackTotal
   integer :: BodyLong_rangeType
   integer :: BodyLong_avgPeriod
   real(dp) :: BodyLong_factor
   integer :: Far_rangeType
   integer :: Far_avgPeriod
   real(dp) :: Far_factor
   integer :: Near_rangeType
   integer :: Near_avgPeriod
   real(dp) :: Near_factor
   integer :: ShadowLong_rangeType
   integer :: ShadowLong_avgPeriod
   real(dp) :: ShadowLong_factor
   integer :: ShadowShort_rangeType
   integer :: ShadowShort_avgPeriod
   real(dp) :: ShadowShort_factor
   ta_ret = 0
   BodyLong_rangeType = TA_Globals%candleSettings(TA_BodyLong)%rangeType
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyLong_factor = TA_Globals%candleSettings(TA_BodyLong)%factor
   Far_rangeType = TA_Globals%candleSettings(TA_Far)%rangeType
   Far_avgPeriod = TA_Globals%candleSettings(TA_Far)%avgPeriod
   Far_factor = TA_Globals%candleSettings(TA_Far)%factor
   Near_rangeType = TA_Globals%candleSettings(TA_Near)%rangeType
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   Near_factor = TA_Globals%candleSettings(TA_Near)%factor
   ShadowLong_rangeType = TA_Globals%candleSettings(TA_ShadowLong)%rangeType
   ShadowLong_avgPeriod = TA_Globals%candleSettings(TA_ShadowLong)%avgPeriod
   ShadowLong_factor = TA_Globals%candleSettings(TA_ShadowLong)%factor
   ShadowShort_rangeType = TA_Globals%candleSettings(TA_ShadowShort)%rangeType
   ShadowShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowShort)%avgPeriod
   ShadowShort_factor = TA_Globals%candleSettings(TA_ShadowShort)%factor
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   lookbackTotal = TA_CDLADVANCEBLOCK_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (((((BodyLong_rangeType == TA_RangeType_RealBody) .and. (Far_rangeType == TA_RangeType_HighLow)) .and. (Near_rangeType ==  &
      TA_RangeType_HighLow)) .and. (ShadowLong_rangeType == TA_RangeType_RealBody)) .and. (ShadowShort_rangeType ==  &
      TA_RangeType_Shadows)) then
      ShadowShortPeriodTotal(2) = 0
      ShadowShortPeriodTotal(1) = 0
      ShadowShortPeriodTotal(0) = 0
      ShadowShortTrailingIdx = startIdx - ShadowShort_avgPeriod
      ShadowLongPeriodTotal(1) = 0
      ShadowLongPeriodTotal(0) = 0
      ShadowLongTrailingIdx = startIdx - ShadowLong_avgPeriod
      NearPeriodTotal(2) = 0
      NearPeriodTotal(1) = 0
      NearPeriodTotal(0) = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      FarPeriodTotal(2) = 0
      FarPeriodTotal(1) = 0
      FarPeriodTotal(0) = 0
      FarTrailingIdx = startIdx - Far_avgPeriod
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = ShadowShortTrailingIdx
      do while (i < startIdx)
         ShadowShortPeriodTotal(2) = ShadowShortPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
            merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
            (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
            TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
         ShadowShortPeriodTotal(1) = ShadowShortPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
            TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
         ShadowShortPeriodTotal(0) = ShadowShortPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
            (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowLongTrailingIdx
      do while (i < startIdx)
         ShadowLongPeriodTotal(1) = ShadowLongPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i  &
            - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
            inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
            1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         ShadowLongPeriodTotal(0) = ShadowLongPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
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
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      ShadowShortPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
         merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
         (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
         (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows  &
         == TA_RangeType_RealBody))
      ShadowShortPeriodTotalTrailRange1 = merge(abs((inClose((ShadowShortTrailingIdx - 1)) - inOpen((ShadowShortTrailingIdx -  &
         1)))), merge((inHigh((ShadowShortTrailingIdx - 1)) - inLow((ShadowShortTrailingIdx - 1))),  &
         merge(((inHigh((ShadowShortTrailingIdx - 1)) - merge(inClose((ShadowShortTrailingIdx - 1)),  &
         inOpen((ShadowShortTrailingIdx - 1)), (inClose((ShadowShortTrailingIdx - 1)) >= inOpen((ShadowShortTrailingIdx - 1)))))  &
         + (merge(inOpen((ShadowShortTrailingIdx - 1)), inClose((ShadowShortTrailingIdx - 1)), (inClose((ShadowShortTrailingIdx -  &
         1)) >= inOpen((ShadowShortTrailingIdx - 1)))) - inLow((ShadowShortTrailingIdx - 1)))), real(0, dp),  &
         (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows  &
         == TA_RangeType_RealBody))
      ShadowShortPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
         merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows  &
         == TA_RangeType_RealBody))
      ShadowShortPeriodTotalTrailRange2 = merge(abs((inClose((ShadowShortTrailingIdx - 2)) - inOpen((ShadowShortTrailingIdx -  &
         2)))), merge((inHigh((ShadowShortTrailingIdx - 2)) - inLow((ShadowShortTrailingIdx - 2))),  &
         merge(((inHigh((ShadowShortTrailingIdx - 2)) - merge(inClose((ShadowShortTrailingIdx - 2)),  &
         inOpen((ShadowShortTrailingIdx - 2)), (inClose((ShadowShortTrailingIdx - 2)) >= inOpen((ShadowShortTrailingIdx - 2)))))  &
         + (merge(inOpen((ShadowShortTrailingIdx - 2)), inClose((ShadowShortTrailingIdx - 2)), (inClose((ShadowShortTrailingIdx -  &
         2)) >= inOpen((ShadowShortTrailingIdx - 2)))) - inLow((ShadowShortTrailingIdx - 2)))), real(0, dp),  &
         (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows  &
         == TA_RangeType_RealBody))
      ShadowLongPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
         merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
         (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
         (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
         (TA_RangeType_RealBody == TA_RangeType_RealBody))
      ShadowLongPeriodTotalTrailRange1 = merge(abs((inClose((ShadowLongTrailingIdx - 1)) - inOpen((ShadowLongTrailingIdx - 1)))),  &
         merge((inHigh((ShadowLongTrailingIdx - 1)) - inLow((ShadowLongTrailingIdx - 1))), merge(((inHigh((ShadowLongTrailingIdx  &
         - 1)) - merge(inClose((ShadowLongTrailingIdx - 1)), inOpen((ShadowLongTrailingIdx - 1)), (inClose((ShadowLongTrailingIdx  &
         - 1)) >= inOpen((ShadowLongTrailingIdx - 1))))) + (merge(inOpen((ShadowLongTrailingIdx - 1)),  &
         inClose((ShadowLongTrailingIdx - 1)), (inClose((ShadowLongTrailingIdx - 1)) >= inOpen((ShadowLongTrailingIdx - 1)))) -  &
         inLow((ShadowLongTrailingIdx - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
         (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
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
            outInteger(outIdx) = iand((-100), (-merge(1, 0, (((((((((inClose(i) > inClose((i - 1))) .and. (inClose((i - 1)) >  &
               inClose((i - 2)))) .and. (inOpen((i - 1)) > inOpen((i - 2)))) .and. (inOpen((i - 1)) <= (inClose((i - 2)) +  &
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
               TA_RangeType_Shadows)))))) .and. (abs((inClose((i - 2)) - inOpen((i - 2)))) > ((BodyLong_factor *  &
               merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and. ((inHigh((i - 2)) -  &
               merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) < ((ShadowShort_factor *  &
               merge((ShadowShortPeriodTotal(2) / ShadowShort_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (ShadowShort_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows))))) .and. (((((abs((inClose((i - 1)) -  &
               inOpen((i - 1)))) < (abs((inClose((i - 2)) - inOpen((i - 2)))) - ((Far_factor * merge((FarPeriodTotal(2) /  &
               Far_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
               merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Far_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) < (abs((inClose((i - 1)) -  &
               inOpen((i - 1)))) + ((Near_factor * merge((NearPeriodTotal(1) / Near_avgPeriod), merge(abs((inClose((i - 1)) -  &
               inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)),  &
               inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i -  &
               1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
               (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod  &
               /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .or. (abs((inClose(i) -  &
               inOpen(i))) < (abs((inClose((i - 1)) - inOpen((i - 1)))) - ((Far_factor * merge((FarPeriodTotal(1) /  &
               Far_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
               merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
               (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Far_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .or. (((abs((inClose(i) - inOpen(i))) < abs((inClose((i - 1))  &
               - inOpen((i - 1))))) .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) < abs((inClose((i - 2)) - inOpen((i -  &
               2)))))) .and. (((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) > ((ShadowShort_factor *  &
               merge((ShadowShortPeriodTotal(0) / ShadowShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
               inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
               inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
               (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)),  &
               (ShadowShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows)))) .or.  &
               ((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) >  &
               ((ShadowShort_factor * merge((ShadowShortPeriodTotal(1) / ShadowShort_avgPeriod), merge(abs((inClose((i - 1)) -  &
               inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)),  &
               inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i -  &
               1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
               (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)),  &
               (ShadowShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows)))))))  &
               .or. ((abs((inClose(i) - inOpen(i))) < abs((inClose((i - 1)) - inOpen((i - 1))))) .and. ((inHigh(i) -  &
               merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) > ((ShadowLong_factor * merge((ShadowLongPeriodTotal(0) /  &
               ShadowLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
               merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
               TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (ShadowLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         ShadowShortPeriodTotalRange0 = merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
            merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) -  &
            inLow(i))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
            TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
         ShadowShortPeriodTotalTrailRange0 = merge(abs((inClose(ShadowShortTrailingIdx) - inOpen(ShadowShortTrailingIdx))),  &
            merge((inHigh(ShadowShortTrailingIdx) - inLow(ShadowShortTrailingIdx)), merge(((inHigh(ShadowShortTrailingIdx) -  &
            merge(inClose(ShadowShortTrailingIdx), inOpen(ShadowShortTrailingIdx), (inClose(ShadowShortTrailingIdx) >=  &
            inOpen(ShadowShortTrailingIdx)))) + (merge(inOpen(ShadowShortTrailingIdx), inClose(ShadowShortTrailingIdx),  &
            (inClose(ShadowShortTrailingIdx) >= inOpen(ShadowShortTrailingIdx))) - inLow(ShadowShortTrailingIdx))), real(0, dp),  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody))
         ShadowShortPeriodTotal(2) = ShadowShortPeriodTotal(2) + (ShadowShortPeriodTotalRange2 -  &
            ShadowShortPeriodTotalTrailRange2)
         ShadowShortPeriodTotal(1) = ShadowShortPeriodTotal(1) + (ShadowShortPeriodTotalRange1 -  &
            ShadowShortPeriodTotalTrailRange1)
         ShadowShortPeriodTotal(0) = ShadowShortPeriodTotal(0) + (ShadowShortPeriodTotalRange0 -  &
            ShadowShortPeriodTotalTrailRange0)
         ShadowShortPeriodTotalRange2 = ShadowShortPeriodTotalRange1
         ShadowShortPeriodTotalTrailRange2 = ShadowShortPeriodTotalTrailRange1
         ShadowShortPeriodTotalRange1 = ShadowShortPeriodTotalRange0
         ShadowShortPeriodTotalTrailRange1 = ShadowShortPeriodTotalTrailRange0
         ShadowLongPeriodTotalRange0 = merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
            merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) -  &
            inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         ShadowLongPeriodTotalTrailRange0 = merge(abs((inClose(ShadowLongTrailingIdx) - inOpen(ShadowLongTrailingIdx))),  &
            merge((inHigh(ShadowLongTrailingIdx) - inLow(ShadowLongTrailingIdx)), merge(((inHigh(ShadowLongTrailingIdx) -  &
            merge(inClose(ShadowLongTrailingIdx), inOpen(ShadowLongTrailingIdx), (inClose(ShadowLongTrailingIdx) >=  &
            inOpen(ShadowLongTrailingIdx)))) + (merge(inOpen(ShadowLongTrailingIdx), inClose(ShadowLongTrailingIdx),  &
            (inClose(ShadowLongTrailingIdx) >= inOpen(ShadowLongTrailingIdx))) - inLow(ShadowLongTrailingIdx))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         ShadowLongPeriodTotal(1) = ShadowLongPeriodTotal(1) + (ShadowLongPeriodTotalRange1 - ShadowLongPeriodTotalTrailRange1)
         ShadowLongPeriodTotal(0) = ShadowLongPeriodTotal(0) + (ShadowLongPeriodTotalRange0 - ShadowLongPeriodTotalTrailRange0)
         ShadowLongPeriodTotalRange1 = ShadowLongPeriodTotalRange0
         ShadowLongPeriodTotalTrailRange1 = ShadowLongPeriodTotalTrailRange0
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
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - 2)) -  &
            inOpen((BodyLongTrailingIdx - 2)))), merge((inHigh((BodyLongTrailingIdx - 2)) - inLow((BodyLongTrailingIdx - 2))),  &
            merge(((inHigh((BodyLongTrailingIdx - 2)) - merge(inClose((BodyLongTrailingIdx - 2)), inOpen((BodyLongTrailingIdx -  &
            2)), (inClose((BodyLongTrailingIdx - 2)) >= inOpen((BodyLongTrailingIdx - 2))))) + (merge(inOpen((BodyLongTrailingIdx  &
            - 2)), inClose((BodyLongTrailingIdx - 2)), (inClose((BodyLongTrailingIdx - 2)) >= inOpen((BodyLongTrailingIdx - 2))))  &
            - inLow((BodyLongTrailingIdx - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         i = i + 1
         ShadowShortTrailingIdx = ShadowShortTrailingIdx + 1
         ShadowLongTrailingIdx = ShadowLongTrailingIdx + 1
         NearTrailingIdx = NearTrailingIdx + 1
         FarTrailingIdx = FarTrailingIdx + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      ShadowShortPeriodTotal(2) = 0
      ShadowShortPeriodTotal(1) = 0
      ShadowShortPeriodTotal(0) = 0
      ShadowShortTrailingIdx = startIdx - ShadowShort_avgPeriod
      ShadowLongPeriodTotal(1) = 0
      ShadowLongPeriodTotal(0) = 0
      ShadowLongTrailingIdx = startIdx - ShadowLong_avgPeriod
      NearPeriodTotal(2) = 0
      NearPeriodTotal(1) = 0
      NearPeriodTotal(0) = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      FarPeriodTotal(2) = 0
      FarPeriodTotal(1) = 0
      FarPeriodTotal(0) = 0
      FarTrailingIdx = startIdx - Far_avgPeriod
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = ShadowShortTrailingIdx
      do while (i < startIdx)
         ShadowShortPeriodTotal(2) = ShadowShortPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
            merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
            (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2)))) - inLow((i - 2)))), real(0, dp), (ShadowShort_rangeType == TA_RangeType_Shadows)), (ShadowShort_rangeType ==  &
            TA_RangeType_HighLow)), (ShadowShort_rangeType == TA_RangeType_RealBody))
         ShadowShortPeriodTotal(1) = ShadowShortPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (ShadowShort_rangeType == TA_RangeType_Shadows)), (ShadowShort_rangeType ==  &
            TA_RangeType_HighLow)), (ShadowShort_rangeType == TA_RangeType_RealBody))
         ShadowShortPeriodTotal(0) = ShadowShortPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowShort_rangeType == TA_RangeType_Shadows)),  &
            (ShadowShort_rangeType == TA_RangeType_HighLow)), (ShadowShort_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowLongTrailingIdx
      do while (i < startIdx)
         ShadowLongPeriodTotal(1) = ShadowLongPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i  &
            - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
            inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
            1)))), real(0, dp), (ShadowLong_rangeType == TA_RangeType_Shadows)), (ShadowLong_rangeType == TA_RangeType_HighLow)),  &
            (ShadowLong_rangeType == TA_RangeType_RealBody))
         ShadowLongPeriodTotal(0) = ShadowLongPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowLong_rangeType == TA_RangeType_Shadows)),  &
            (ShadowLong_rangeType == TA_RangeType_HighLow)), (ShadowLong_rangeType == TA_RangeType_RealBody))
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
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      ShadowShortPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
         merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
         (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
         (ShadowShort_rangeType == TA_RangeType_Shadows)), (ShadowShort_rangeType == TA_RangeType_HighLow)),  &
         (ShadowShort_rangeType == TA_RangeType_RealBody))
      ShadowShortPeriodTotalTrailRange1 = merge(abs((inClose((ShadowShortTrailingIdx - 1)) - inOpen((ShadowShortTrailingIdx -  &
         1)))), merge((inHigh((ShadowShortTrailingIdx - 1)) - inLow((ShadowShortTrailingIdx - 1))),  &
         merge(((inHigh((ShadowShortTrailingIdx - 1)) - merge(inClose((ShadowShortTrailingIdx - 1)),  &
         inOpen((ShadowShortTrailingIdx - 1)), (inClose((ShadowShortTrailingIdx - 1)) >= inOpen((ShadowShortTrailingIdx - 1)))))  &
         + (merge(inOpen((ShadowShortTrailingIdx - 1)), inClose((ShadowShortTrailingIdx - 1)), (inClose((ShadowShortTrailingIdx -  &
         1)) >= inOpen((ShadowShortTrailingIdx - 1)))) - inLow((ShadowShortTrailingIdx - 1)))), real(0, dp),  &
         (ShadowShort_rangeType == TA_RangeType_Shadows)), (ShadowShort_rangeType == TA_RangeType_HighLow)),  &
         (ShadowShort_rangeType == TA_RangeType_RealBody))
      ShadowShortPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
         merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (ShadowShort_rangeType == TA_RangeType_Shadows)), (ShadowShort_rangeType == TA_RangeType_HighLow)),  &
         (ShadowShort_rangeType == TA_RangeType_RealBody))
      ShadowShortPeriodTotalTrailRange2 = merge(abs((inClose((ShadowShortTrailingIdx - 2)) - inOpen((ShadowShortTrailingIdx -  &
         2)))), merge((inHigh((ShadowShortTrailingIdx - 2)) - inLow((ShadowShortTrailingIdx - 2))),  &
         merge(((inHigh((ShadowShortTrailingIdx - 2)) - merge(inClose((ShadowShortTrailingIdx - 2)),  &
         inOpen((ShadowShortTrailingIdx - 2)), (inClose((ShadowShortTrailingIdx - 2)) >= inOpen((ShadowShortTrailingIdx - 2)))))  &
         + (merge(inOpen((ShadowShortTrailingIdx - 2)), inClose((ShadowShortTrailingIdx - 2)), (inClose((ShadowShortTrailingIdx -  &
         2)) >= inOpen((ShadowShortTrailingIdx - 2)))) - inLow((ShadowShortTrailingIdx - 2)))), real(0, dp),  &
         (ShadowShort_rangeType == TA_RangeType_Shadows)), (ShadowShort_rangeType == TA_RangeType_HighLow)),  &
         (ShadowShort_rangeType == TA_RangeType_RealBody))
      ShadowLongPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
         merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
         (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
         (ShadowLong_rangeType == TA_RangeType_Shadows)), (ShadowLong_rangeType == TA_RangeType_HighLow)), (ShadowLong_rangeType  &
         == TA_RangeType_RealBody))
      ShadowLongPeriodTotalTrailRange1 = merge(abs((inClose((ShadowLongTrailingIdx - 1)) - inOpen((ShadowLongTrailingIdx - 1)))),  &
         merge((inHigh((ShadowLongTrailingIdx - 1)) - inLow((ShadowLongTrailingIdx - 1))), merge(((inHigh((ShadowLongTrailingIdx  &
         - 1)) - merge(inClose((ShadowLongTrailingIdx - 1)), inOpen((ShadowLongTrailingIdx - 1)), (inClose((ShadowLongTrailingIdx  &
         - 1)) >= inOpen((ShadowLongTrailingIdx - 1))))) + (merge(inOpen((ShadowLongTrailingIdx - 1)),  &
         inClose((ShadowLongTrailingIdx - 1)), (inClose((ShadowLongTrailingIdx - 1)) >= inOpen((ShadowLongTrailingIdx - 1)))) -  &
         inLow((ShadowLongTrailingIdx - 1)))), real(0, dp), (ShadowLong_rangeType == TA_RangeType_Shadows)),  &
         (ShadowLong_rangeType == TA_RangeType_HighLow)), (ShadowLong_rangeType == TA_RangeType_RealBody))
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
            outInteger(outIdx) = iand((-100), (-merge(1, 0, (((((((((inClose(i) > inClose((i - 1))) .and. (inClose((i - 1)) >  &
               inClose((i - 2)))) .and. (inOpen((i - 1)) > inOpen((i - 2)))) .and. (inOpen((i - 1)) <= (inClose((i - 2)) +  &
               ((Near_factor * merge((NearPeriodTotal(2) / Near_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType ==  &
               TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (Near_rangeType == TA_RangeType_Shadows)))))) .and. (inOpen(i) > inOpen((i - 1)))) .and. (inOpen(i) <=  &
               (inClose((i - 1)) + ((Near_factor * merge((NearPeriodTotal(1) / Near_avgPeriod), merge(abs((inClose((i - 1)) -  &
               inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)),  &
               inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i -  &
               1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)),  &
               (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /=  &
               0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType == TA_RangeType_Shadows)))))) .and. (abs((inClose((i - 2)) -  &
               inOpen((i - 2)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i -  &
               2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i -  &
               2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (BodyLong_rangeType ==  &
               TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType ==  &
               TA_RangeType_Shadows))))) .and. ((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) < ((ShadowShort_factor * merge((ShadowShortPeriodTotal(2) / ShadowShort_avgPeriod),  &
               merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2))  &
               - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)),  &
               inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (ShadowShort_rangeType  &
               == TA_RangeType_Shadows)), (ShadowShort_rangeType == TA_RangeType_HighLow)), (ShadowShort_rangeType ==  &
               TA_RangeType_RealBody)), (ShadowShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowShort_rangeType ==  &
               TA_RangeType_Shadows))))) .and. (((((abs((inClose((i - 1)) - inOpen((i - 1)))) < (abs((inClose((i - 2)) -  &
               inOpen((i - 2)))) - ((Far_factor * merge((FarPeriodTotal(2) / Far_avgPeriod), merge(abs((inClose((i - 2)) -  &
               inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)),  &
               inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i -  &
               2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (Far_rangeType == TA_RangeType_Shadows)), (Far_rangeType  &
               == TA_RangeType_HighLow)), (Far_rangeType == TA_RangeType_RealBody)), (Far_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (Far_rangeType == TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) < (abs((inClose((i - 1))  &
               - inOpen((i - 1)))) + ((Near_factor * merge((NearPeriodTotal(1) / Near_avgPeriod), merge(abs((inClose((i - 1)) -  &
               inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)),  &
               inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i -  &
               1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)),  &
               (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /=  &
               0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType == TA_RangeType_Shadows)))))) .or. (abs((inClose(i) -  &
               inOpen(i))) < (abs((inClose((i - 1)) - inOpen((i - 1)))) - ((Far_factor * merge((FarPeriodTotal(1) /  &
               Far_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
               merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
               (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (Far_rangeType == TA_RangeType_Shadows)), (Far_rangeType == TA_RangeType_HighLow)), (Far_rangeType ==  &
               TA_RangeType_RealBody)), (Far_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Far_rangeType ==  &
               TA_RangeType_Shadows)))))) .or. (((abs((inClose(i) - inOpen(i))) < abs((inClose((i - 1)) - inOpen((i - 1)))))  &
               .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) < abs((inClose((i - 2)) - inOpen((i - 2)))))) .and. (((inHigh(i)  &
               - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) > ((ShadowShort_factor *  &
               merge((ShadowShortPeriodTotal(0) / ShadowShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
               inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
               inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowShort_rangeType == TA_RangeType_Shadows)), &
               (ShadowShort_rangeType == TA_RangeType_HighLow)), (ShadowShort_rangeType == TA_RangeType_RealBody)),  &
               (ShadowShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowShort_rangeType == TA_RangeType_Shadows))))  &
               .or. ((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) >  &
               ((ShadowShort_factor * merge((ShadowShortPeriodTotal(1) / ShadowShort_avgPeriod), merge(abs((inClose((i - 1)) -  &
               inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)),  &
               inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i -  &
               1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (ShadowShort_rangeType == TA_RangeType_Shadows)),  &
               (ShadowShort_rangeType == TA_RangeType_HighLow)), (ShadowShort_rangeType == TA_RangeType_RealBody)),  &
               (ShadowShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowShort_rangeType == TA_RangeType_Shadows)))))))  &
               .or. ((abs((inClose(i) - inOpen(i))) < abs((inClose((i - 1)) - inOpen((i - 1))))) .and. ((inHigh(i) -  &
               merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) > ((ShadowLong_factor * merge((ShadowLongPeriodTotal(0) /  &
               ShadowLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
               merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i))), real(0, dp), (ShadowLong_rangeType == TA_RangeType_Shadows)), (ShadowLong_rangeType ==  &
               TA_RangeType_HighLow)), (ShadowLong_rangeType == TA_RangeType_RealBody)), (ShadowLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (ShadowLong_rangeType == TA_RangeType_Shadows))))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         ShadowShortPeriodTotalRange0 = merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
            merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) -  &
            inLow(i))), real(0, dp), (ShadowShort_rangeType == TA_RangeType_Shadows)), (ShadowShort_rangeType ==  &
            TA_RangeType_HighLow)), (ShadowShort_rangeType == TA_RangeType_RealBody))
         ShadowShortPeriodTotalTrailRange0 = merge(abs((inClose(ShadowShortTrailingIdx) - inOpen(ShadowShortTrailingIdx))),  &
            merge((inHigh(ShadowShortTrailingIdx) - inLow(ShadowShortTrailingIdx)), merge(((inHigh(ShadowShortTrailingIdx) -  &
            merge(inClose(ShadowShortTrailingIdx), inOpen(ShadowShortTrailingIdx), (inClose(ShadowShortTrailingIdx) >=  &
            inOpen(ShadowShortTrailingIdx)))) + (merge(inOpen(ShadowShortTrailingIdx), inClose(ShadowShortTrailingIdx),  &
            (inClose(ShadowShortTrailingIdx) >= inOpen(ShadowShortTrailingIdx))) - inLow(ShadowShortTrailingIdx))), real(0, dp),  &
            (ShadowShort_rangeType == TA_RangeType_Shadows)), (ShadowShort_rangeType == TA_RangeType_HighLow)),  &
            (ShadowShort_rangeType == TA_RangeType_RealBody))
         ShadowShortPeriodTotal(2) = ShadowShortPeriodTotal(2) + (ShadowShortPeriodTotalRange2 -  &
            ShadowShortPeriodTotalTrailRange2)
         ShadowShortPeriodTotal(1) = ShadowShortPeriodTotal(1) + (ShadowShortPeriodTotalRange1 -  &
            ShadowShortPeriodTotalTrailRange1)
         ShadowShortPeriodTotal(0) = ShadowShortPeriodTotal(0) + (ShadowShortPeriodTotalRange0 -  &
            ShadowShortPeriodTotalTrailRange0)
         ShadowShortPeriodTotalRange2 = ShadowShortPeriodTotalRange1
         ShadowShortPeriodTotalTrailRange2 = ShadowShortPeriodTotalTrailRange1
         ShadowShortPeriodTotalRange1 = ShadowShortPeriodTotalRange0
         ShadowShortPeriodTotalTrailRange1 = ShadowShortPeriodTotalTrailRange0
         ShadowLongPeriodTotalRange0 = merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
            merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) -  &
            inLow(i))), real(0, dp), (ShadowLong_rangeType == TA_RangeType_Shadows)), (ShadowLong_rangeType ==  &
            TA_RangeType_HighLow)), (ShadowLong_rangeType == TA_RangeType_RealBody))
         ShadowLongPeriodTotalTrailRange0 = merge(abs((inClose(ShadowLongTrailingIdx) - inOpen(ShadowLongTrailingIdx))),  &
            merge((inHigh(ShadowLongTrailingIdx) - inLow(ShadowLongTrailingIdx)), merge(((inHigh(ShadowLongTrailingIdx) -  &
            merge(inClose(ShadowLongTrailingIdx), inOpen(ShadowLongTrailingIdx), (inClose(ShadowLongTrailingIdx) >=  &
            inOpen(ShadowLongTrailingIdx)))) + (merge(inOpen(ShadowLongTrailingIdx), inClose(ShadowLongTrailingIdx),  &
            (inClose(ShadowLongTrailingIdx) >= inOpen(ShadowLongTrailingIdx))) - inLow(ShadowLongTrailingIdx))), real(0, dp),  &
            (ShadowLong_rangeType == TA_RangeType_Shadows)), (ShadowLong_rangeType == TA_RangeType_HighLow)),  &
            (ShadowLong_rangeType == TA_RangeType_RealBody))
         ShadowLongPeriodTotal(1) = ShadowLongPeriodTotal(1) + (ShadowLongPeriodTotalRange1 - ShadowLongPeriodTotalTrailRange1)
         ShadowLongPeriodTotal(0) = ShadowLongPeriodTotal(0) + (ShadowLongPeriodTotalRange0 - ShadowLongPeriodTotalTrailRange0)
         ShadowLongPeriodTotalRange1 = ShadowLongPeriodTotalRange0
         ShadowLongPeriodTotalTrailRange1 = ShadowLongPeriodTotalTrailRange0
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
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - 2)) -  &
            inOpen((BodyLongTrailingIdx - 2)))), merge((inHigh((BodyLongTrailingIdx - 2)) - inLow((BodyLongTrailingIdx - 2))),  &
            merge(((inHigh((BodyLongTrailingIdx - 2)) - merge(inClose((BodyLongTrailingIdx - 2)), inOpen((BodyLongTrailingIdx -  &
            2)), (inClose((BodyLongTrailingIdx - 2)) >= inOpen((BodyLongTrailingIdx - 2))))) + (merge(inOpen((BodyLongTrailingIdx  &
            - 2)), inClose((BodyLongTrailingIdx - 2)), (inClose((BodyLongTrailingIdx - 2)) >= inOpen((BodyLongTrailingIdx - 2))))  &
            - inLow((BodyLongTrailingIdx - 2)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType  &
            == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)))
         i = i + 1
         ShadowShortTrailingIdx = ShadowShortTrailingIdx + 1
         ShadowLongTrailingIdx = ShadowLongTrailingIdx + 1
         NearTrailingIdx = NearTrailingIdx + 1
         FarTrailingIdx = FarTrailingIdx + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLADVANCEBLOCK

end module ta_func_cdladvanceblock
