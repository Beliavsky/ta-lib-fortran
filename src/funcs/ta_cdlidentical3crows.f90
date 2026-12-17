!> Identical Three Crows (Pattern Recognition): TA-Lib's TA_CDLIDENTICAL3CROWS,
!> translated from its C source (src/ta_func/ta_CDLIDENTICAL3CROWS.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlidentical3crows
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLIDENTICAL3CROWS_Lookback, TA_CDLIDENTICAL3CROWS

contains

integer function TA_CDLIDENTICAL3CROWS_Lookback() result(ta_ret)
   integer :: Equal_avgPeriod
   integer :: ShadowVeryShort_avgPeriod
   ta_ret = 0
   Equal_avgPeriod = TA_Globals%candleSettings(TA_Equal)%avgPeriod
   ShadowVeryShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryShort)%avgPeriod
   ta_ret = merge(ShadowVeryShort_avgPeriod, Equal_avgPeriod, (ShadowVeryShort_avgPeriod > Equal_avgPeriod)) + 2
   return
end function TA_CDLIDENTICAL3CROWS_Lookback

integer function TA_CDLIDENTICAL3CROWS(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: EqualPeriodTotal(0:3 - 1)
   real(dp) :: ShadowVeryShortPeriodTotalRange0
   real(dp) :: ShadowVeryShortPeriodTotalTrailRange0
   real(dp) :: ShadowVeryShortPeriodTotalRange1
   real(dp) :: ShadowVeryShortPeriodTotalTrailRange1
   real(dp) :: ShadowVeryShortPeriodTotalRange2
   real(dp) :: ShadowVeryShortPeriodTotalTrailRange2
   real(dp) :: EqualPeriodTotalRange1
   real(dp) :: EqualPeriodTotalTrailRange1
   real(dp) :: EqualPeriodTotalRange2
   real(dp) :: EqualPeriodTotalTrailRange2
   integer :: i
   integer :: outIdx
   integer :: ShadowVeryShortTrailingIdx
   integer :: EqualTrailingIdx
   integer :: lookbackTotal
   integer :: Equal_rangeType
   integer :: Equal_avgPeriod
   real(dp) :: Equal_factor
   integer :: ShadowVeryShort_rangeType
   integer :: ShadowVeryShort_avgPeriod
   real(dp) :: ShadowVeryShort_factor
   ta_ret = 0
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
   lookbackTotal = TA_CDLIDENTICAL3CROWS_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if ((Equal_rangeType == TA_RangeType_HighLow) .and. (ShadowVeryShort_rangeType == TA_RangeType_HighLow)) then
      ShadowVeryShortPeriodTotal(2) = 0
      ShadowVeryShortPeriodTotal(1) = 0
      ShadowVeryShortPeriodTotal(0) = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      EqualPeriodTotal(2) = 0
      EqualPeriodTotal(1) = 0
      EqualPeriodTotal(0) = 0
      EqualTrailingIdx = startIdx - Equal_avgPeriod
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
      i = EqualTrailingIdx
      do while (i < startIdx)
         EqualPeriodTotal(2) = EqualPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         EqualPeriodTotal(1) = EqualPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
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
      EqualPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
         merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow  &
         == TA_RangeType_RealBody))
      EqualPeriodTotalTrailRange2 = merge(abs((inClose((EqualTrailingIdx - 2)) - inOpen((EqualTrailingIdx - 2)))),  &
         merge((inHigh((EqualTrailingIdx - 2)) - inLow((EqualTrailingIdx - 2))), merge(((inHigh((EqualTrailingIdx - 2)) -  &
         merge(inClose((EqualTrailingIdx - 2)), inOpen((EqualTrailingIdx - 2)), (inClose((EqualTrailingIdx - 2)) >=  &
         inOpen((EqualTrailingIdx - 2))))) + (merge(inOpen((EqualTrailingIdx - 2)), inClose((EqualTrailingIdx - 2)),  &
         (inClose((EqualTrailingIdx - 2)) >= inOpen((EqualTrailingIdx - 2)))) - inLow((EqualTrailingIdx - 2)))), real(0, dp),  &
         (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow  &
         == TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i - 2))))) + merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i -  &
            1)))))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 3) then
            outInteger(outIdx) = iand((-100), (-merge(1, 0, ((((((((((merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2))  &
               >= inOpen((i - 2)))) - inLow((i - 2))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(2) /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i -  &
               2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)))) .and. ((merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i -  &
               1)) >= inOpen((i - 1)))) - inLow((i - 1))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(1) /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
               1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
               (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. ((merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
               - inLow(i)) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(0) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), &
               (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. (inClose((i - 2)) > inClose((i - 1)))) .and. (inClose((i  &
               - 1)) > inClose(i))) .and. (inOpen((i - 1)) <= (inClose((i - 2)) + ((Equal_factor * merge((EqualPeriodTotal(2) /  &
               Equal_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
               merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. (inOpen((i - 1)) >= (inClose((i - 2)) - ((Equal_factor *  &
               merge((EqualPeriodTotal(2) / Equal_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
               2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
               2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. (inOpen(i) <= (inClose((i - 1)) +  &
               ((Equal_factor * merge((EqualPeriodTotal(1) / Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. (inOpen(i) >= (inClose((i - 1)) -  &
               ((Equal_factor * merge((EqualPeriodTotal(1) / Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))))))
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
         EqualPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         EqualPeriodTotalTrailRange1 = merge(abs((inClose((EqualTrailingIdx - 1)) - inOpen((EqualTrailingIdx - 1)))),  &
            merge((inHigh((EqualTrailingIdx - 1)) - inLow((EqualTrailingIdx - 1))), merge(((inHigh((EqualTrailingIdx - 1)) -  &
            merge(inClose((EqualTrailingIdx - 1)), inOpen((EqualTrailingIdx - 1)), (inClose((EqualTrailingIdx - 1)) >=  &
            inOpen((EqualTrailingIdx - 1))))) + (merge(inOpen((EqualTrailingIdx - 1)), inClose((EqualTrailingIdx - 1)),  &
            (inClose((EqualTrailingIdx - 1)) >= inOpen((EqualTrailingIdx - 1)))) - inLow((EqualTrailingIdx - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         EqualPeriodTotal(2) = EqualPeriodTotal(2) + (EqualPeriodTotalRange2 - EqualPeriodTotalTrailRange2)
         EqualPeriodTotal(1) = EqualPeriodTotal(1) + (EqualPeriodTotalRange1 - EqualPeriodTotalTrailRange1)
         EqualPeriodTotalRange2 = EqualPeriodTotalRange1
         EqualPeriodTotalTrailRange2 = EqualPeriodTotalTrailRange1
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         EqualTrailingIdx = EqualTrailingIdx + 1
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
      EqualPeriodTotal(2) = 0
      EqualPeriodTotal(1) = 0
      EqualPeriodTotal(0) = 0
      EqualTrailingIdx = startIdx - Equal_avgPeriod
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
      i = EqualTrailingIdx
      do while (i < startIdx)
         EqualPeriodTotal(2) = EqualPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody))
         EqualPeriodTotal(1) = EqualPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody))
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
      EqualPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
         merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
         TA_RangeType_RealBody))
      EqualPeriodTotalTrailRange2 = merge(abs((inClose((EqualTrailingIdx - 2)) - inOpen((EqualTrailingIdx - 2)))),  &
         merge((inHigh((EqualTrailingIdx - 2)) - inLow((EqualTrailingIdx - 2))), merge(((inHigh((EqualTrailingIdx - 2)) -  &
         merge(inClose((EqualTrailingIdx - 2)), inOpen((EqualTrailingIdx - 2)), (inClose((EqualTrailingIdx - 2)) >=  &
         inOpen((EqualTrailingIdx - 2))))) + (merge(inOpen((EqualTrailingIdx - 2)), inClose((EqualTrailingIdx - 2)),  &
         (inClose((EqualTrailingIdx - 2)) >= inOpen((EqualTrailingIdx - 2)))) - inLow((EqualTrailingIdx - 2)))), real(0, dp),  &
         (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
         TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i - 2))))) + merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i -  &
            1)))))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 3) then
            outInteger(outIdx) = iand((-100), (-merge(1, 0, ((((((((((merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2))  &
               >= inOpen((i - 2)))) - inLow((i - 2))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(2) /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i -  &
               2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
               (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows)))) .and. ((merge(inOpen((i - 1)), inClose((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(1) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody)),  &
               (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowVeryShort_rangeType ==  &
               TA_RangeType_Shadows))))) .and. ((merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i)) <  &
               ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(0) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), &
               (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows))))) .and. (inClose((i - 2)) > inClose((i - 1)))) .and.  &
               (inClose((i - 1)) > inClose(i))) .and. (inOpen((i - 1)) <= (inClose((i - 2)) + ((Equal_factor *  &
               merge((EqualPeriodTotal(2) / Equal_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
               2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
               2)))), real(0, dp), (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)),  &
               (Equal_rangeType == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (Equal_rangeType == TA_RangeType_Shadows)))))) .and. (inOpen((i - 1)) >= (inClose((i - 2)) - ((Equal_factor *  &
               merge((EqualPeriodTotal(2) / Equal_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
               2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
               2)))), real(0, dp), (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)),  &
               (Equal_rangeType == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (Equal_rangeType == TA_RangeType_Shadows)))))) .and. (inOpen(i) <= (inClose((i - 1)) + ((Equal_factor *  &
               merge((EqualPeriodTotal(1) / Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
               1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
               inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
               1)))), real(0, dp), (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)),  &
               (Equal_rangeType == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (Equal_rangeType == TA_RangeType_Shadows)))))) .and. (inOpen(i) >= (inClose((i - 1)) - ((Equal_factor *  &
               merge((EqualPeriodTotal(1) / Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
               1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
               inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
               1)))), real(0, dp), (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)),  &
               (Equal_rangeType == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (Equal_rangeType == TA_RangeType_Shadows)))))))))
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
         EqualPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody))
         EqualPeriodTotalTrailRange1 = merge(abs((inClose((EqualTrailingIdx - 1)) - inOpen((EqualTrailingIdx - 1)))),  &
            merge((inHigh((EqualTrailingIdx - 1)) - inLow((EqualTrailingIdx - 1))), merge(((inHigh((EqualTrailingIdx - 1)) -  &
            merge(inClose((EqualTrailingIdx - 1)), inOpen((EqualTrailingIdx - 1)), (inClose((EqualTrailingIdx - 1)) >=  &
            inOpen((EqualTrailingIdx - 1))))) + (merge(inOpen((EqualTrailingIdx - 1)), inClose((EqualTrailingIdx - 1)),  &
            (inClose((EqualTrailingIdx - 1)) >= inOpen((EqualTrailingIdx - 1)))) - inLow((EqualTrailingIdx - 1)))), real(0, dp),  &
            (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody))
         EqualPeriodTotal(2) = EqualPeriodTotal(2) + (EqualPeriodTotalRange2 - EqualPeriodTotalTrailRange2)
         EqualPeriodTotal(1) = EqualPeriodTotal(1) + (EqualPeriodTotalRange1 - EqualPeriodTotalTrailRange1)
         EqualPeriodTotalRange2 = EqualPeriodTotalRange1
         EqualPeriodTotalTrailRange2 = EqualPeriodTotalTrailRange1
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         EqualTrailingIdx = EqualTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLIDENTICAL3CROWS

end module ta_func_cdlidentical3crows
