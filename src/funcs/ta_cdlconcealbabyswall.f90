!> Concealing Baby Swallow (Pattern Recognition): TA-Lib's TA_CDLCONCEALBABYSWALL,
!> translated from its C source (src/ta_func/ta_CDLCONCEALBABYSWALL.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlconcealbabyswall
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLCONCEALBABYSWALL_Lookback, TA_CDLCONCEALBABYSWALL

contains

integer function TA_CDLCONCEALBABYSWALL_Lookback() result(ta_ret)
   integer :: ShadowVeryShort_avgPeriod
   ta_ret = 0
   ShadowVeryShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryShort)%avgPeriod
   ta_ret = ShadowVeryShort_avgPeriod + 3
   return
end function TA_CDLCONCEALBABYSWALL_Lookback

integer function TA_CDLCONCEALBABYSWALL(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: ShadowVeryShortPeriodTotal(0:4 - 1)
   real(dp) :: ShadowVeryShortPeriodTotalRange1
   real(dp) :: ShadowVeryShortPeriodTotalTrailRange1
   real(dp) :: ShadowVeryShortPeriodTotalRange2
   real(dp) :: ShadowVeryShortPeriodTotalTrailRange2
   real(dp) :: ShadowVeryShortPeriodTotalRange3
   real(dp) :: ShadowVeryShortPeriodTotalTrailRange3
   integer :: i
   integer :: outIdx
   integer :: ShadowVeryShortTrailingIdx
   integer :: lookbackTotal
   integer :: ShadowVeryShort_rangeType
   integer :: ShadowVeryShort_avgPeriod
   real(dp) :: ShadowVeryShort_factor
   ta_ret = 0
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
   lookbackTotal = TA_CDLCONCEALBABYSWALL_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (ShadowVeryShort_rangeType == TA_RangeType_RealBody) then
      ShadowVeryShortPeriodTotal(3) = 0
      ShadowVeryShortPeriodTotal(2) = 0
      ShadowVeryShortPeriodTotal(1) = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal(3) = ShadowVeryShortPeriodTotal(3) + merge(abs((inClose((i - 3)) - inOpen((i - 3)))),  &
            merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)),  &
            (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i -  &
            3)))) - inLow((i - 3)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(2) = ShadowVeryShortPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
            merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
            (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      ShadowVeryShortPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i -  &
         2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
         (TA_RangeType_RealBody == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalTrailRange2 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 2)) -  &
         inOpen((ShadowVeryShortTrailingIdx - 2)))), merge((inHigh((ShadowVeryShortTrailingIdx - 2)) -  &
         inLow((ShadowVeryShortTrailingIdx - 2))), merge(((inHigh((ShadowVeryShortTrailingIdx - 2)) -  &
         merge(inClose((ShadowVeryShortTrailingIdx - 2)), inOpen((ShadowVeryShortTrailingIdx - 2)),  &
         (inClose((ShadowVeryShortTrailingIdx - 2)) >= inOpen((ShadowVeryShortTrailingIdx - 2))))) +  &
         (merge(inOpen((ShadowVeryShortTrailingIdx - 2)), inClose((ShadowVeryShortTrailingIdx - 2)),  &
         (inClose((ShadowVeryShortTrailingIdx - 2)) >= inOpen((ShadowVeryShortTrailingIdx - 2)))) -  &
         inLow((ShadowVeryShortTrailingIdx - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
         (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalRange3 = merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) - inLow((i -  &
         3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) +  &
         (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0, dp),  &
         (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
         (TA_RangeType_RealBody == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalTrailRange3 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 3)) -  &
         inOpen((ShadowVeryShortTrailingIdx - 3)))), merge((inHigh((ShadowVeryShortTrailingIdx - 3)) -  &
         inLow((ShadowVeryShortTrailingIdx - 3))), merge(((inHigh((ShadowVeryShortTrailingIdx - 3)) -  &
         merge(inClose((ShadowVeryShortTrailingIdx - 3)), inOpen((ShadowVeryShortTrailingIdx - 3)),  &
         (inClose((ShadowVeryShortTrailingIdx - 3)) >= inOpen((ShadowVeryShortTrailingIdx - 3))))) +  &
         (merge(inOpen((ShadowVeryShortTrailingIdx - 3)), inClose((ShadowVeryShortTrailingIdx - 3)),  &
         (inClose((ShadowVeryShortTrailingIdx - 3)) >= inOpen((ShadowVeryShortTrailingIdx - 3)))) -  &
         inLow((ShadowVeryShortTrailingIdx - 3)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
         (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (.not. (inClose((i - 3)) >= inOpen((i - 3))))) + merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i -  &
            2)))))) + merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i - 1)))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, ((((((((((.not. (inClose(i) >= inOpen(i))) .and. ((merge(inOpen((i - 3)), &
               inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(3) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), &
               merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)),  &
               (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i  &
               - 3)))) - inLow((i - 3)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /=  &
               0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and. ((inHigh((i - 3)) -  &
               merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(3) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), &
               merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)),  &
               (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i  &
               - 3)))) - inLow((i - 3)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /=  &
               0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and. ((merge(inOpen((i -  &
               2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(2) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /=  &
               0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and. ((inHigh((i - 2)) -  &
               merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(2) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /=  &
               0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and. ((((inOpen((i - 1)) <  &
               inOpen((i - 2))) .and. (inOpen((i - 1)) < inClose((i - 2)))) .and. (inClose((i - 1)) < inOpen((i - 2)))) .and.  &
               (inClose((i - 1)) < inClose((i - 2))))) .and. ((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) > ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(1) /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
               1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
               (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
               (TA_RangeType_RealBody == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and. (inHigh((i - 1)) > inClose((i - 2)))) .and. (inHigh(i) >  &
               inHigh((i - 1)))) .and. (inLow(i) < inLow((i - 1)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         ShadowVeryShortPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
            1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotalTrailRange1 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 1)) -  &
            inOpen((ShadowVeryShortTrailingIdx - 1)))), merge((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
            inLow((ShadowVeryShortTrailingIdx - 1))), merge(((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
            merge(inClose((ShadowVeryShortTrailingIdx - 1)), inOpen((ShadowVeryShortTrailingIdx - 1)),  &
            (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1))))) +  &
            (merge(inOpen((ShadowVeryShortTrailingIdx - 1)), inClose((ShadowVeryShortTrailingIdx - 1)),  &
            (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1)))) -  &
            inLow((ShadowVeryShortTrailingIdx - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(3) = ShadowVeryShortPeriodTotal(3) + (ShadowVeryShortPeriodTotalRange3 -  &
            ShadowVeryShortPeriodTotalTrailRange3)
         ShadowVeryShortPeriodTotal(2) = ShadowVeryShortPeriodTotal(2) + (ShadowVeryShortPeriodTotalRange2 -  &
            ShadowVeryShortPeriodTotalTrailRange2)
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + (ShadowVeryShortPeriodTotalRange1 -  &
            ShadowVeryShortPeriodTotalTrailRange1)
         ShadowVeryShortPeriodTotalRange3 = ShadowVeryShortPeriodTotalRange2
         ShadowVeryShortPeriodTotalTrailRange3 = ShadowVeryShortPeriodTotalTrailRange2
         ShadowVeryShortPeriodTotalRange2 = ShadowVeryShortPeriodTotalRange1
         ShadowVeryShortPeriodTotalTrailRange2 = ShadowVeryShortPeriodTotalTrailRange1
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (ShadowVeryShort_rangeType == TA_RangeType_HighLow) then
      ShadowVeryShortPeriodTotal(3) = 0
      ShadowVeryShortPeriodTotal(2) = 0
      ShadowVeryShortPeriodTotal(1) = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal(3) = ShadowVeryShortPeriodTotal(3) + merge(abs((inClose((i - 3)) - inOpen((i - 3)))),  &
            merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)),  &
            (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i -  &
            3)))) - inLow((i - 3)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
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
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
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
      ShadowVeryShortPeriodTotalRange3 = merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) - inLow((i -  &
         3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) +  &
         (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0, dp),  &
         (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow  &
         == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalTrailRange3 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 3)) -  &
         inOpen((ShadowVeryShortTrailingIdx - 3)))), merge((inHigh((ShadowVeryShortTrailingIdx - 3)) -  &
         inLow((ShadowVeryShortTrailingIdx - 3))), merge(((inHigh((ShadowVeryShortTrailingIdx - 3)) -  &
         merge(inClose((ShadowVeryShortTrailingIdx - 3)), inOpen((ShadowVeryShortTrailingIdx - 3)),  &
         (inClose((ShadowVeryShortTrailingIdx - 3)) >= inOpen((ShadowVeryShortTrailingIdx - 3))))) +  &
         (merge(inOpen((ShadowVeryShortTrailingIdx - 3)), inClose((ShadowVeryShortTrailingIdx - 3)),  &
         (inClose((ShadowVeryShortTrailingIdx - 3)) >= inOpen((ShadowVeryShortTrailingIdx - 3)))) -  &
         inLow((ShadowVeryShortTrailingIdx - 3)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
         (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (.not. (inClose((i - 3)) >= inOpen((i - 3))))) + merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i -  &
            2)))))) + merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i - 1)))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, ((((((((((.not. (inClose(i) >= inOpen(i))) .and. ((merge(inOpen((i - 3)), &
               inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(3) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), &
               merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)),  &
               (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i  &
               - 3)))) - inLow((i - 3)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp)))  &
               / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. ((inHigh((i - 3)) -  &
               merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(3) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), &
               merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)),  &
               (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i  &
               - 3)))) - inLow((i - 3)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp)))  &
               / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. ((merge(inOpen((i - 2)),  &
               inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(2) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp)))  &
               / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. ((inHigh((i - 2)) -  &
               merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(2) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp)))  &
               / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. ((((inOpen((i - 1)) < inOpen((i -  &
               2))) .and. (inOpen((i - 1)) < inClose((i - 2)))) .and. (inClose((i - 1)) < inOpen((i - 2)))) .and. (inClose((i -  &
               1)) < inClose((i - 2))))) .and. ((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
               inOpen((i - 1))))) > ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(1) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1))  &
               - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)),  &
               inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
               TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows))))) .and. (inHigh((i - 1)) > inClose((i - 2)))) .and. (inHigh(i) > inHigh((i - 1)))) .and.  &
               (inLow(i) < inLow((i - 1)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         ShadowVeryShortPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
            1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotalTrailRange1 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 1)) -  &
            inOpen((ShadowVeryShortTrailingIdx - 1)))), merge((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
            inLow((ShadowVeryShortTrailingIdx - 1))), merge(((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
            merge(inClose((ShadowVeryShortTrailingIdx - 1)), inOpen((ShadowVeryShortTrailingIdx - 1)),  &
            (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1))))) +  &
            (merge(inOpen((ShadowVeryShortTrailingIdx - 1)), inClose((ShadowVeryShortTrailingIdx - 1)),  &
            (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1)))) -  &
            inLow((ShadowVeryShortTrailingIdx - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(3) = ShadowVeryShortPeriodTotal(3) + (ShadowVeryShortPeriodTotalRange3 -  &
            ShadowVeryShortPeriodTotalTrailRange3)
         ShadowVeryShortPeriodTotal(2) = ShadowVeryShortPeriodTotal(2) + (ShadowVeryShortPeriodTotalRange2 -  &
            ShadowVeryShortPeriodTotalTrailRange2)
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + (ShadowVeryShortPeriodTotalRange1 -  &
            ShadowVeryShortPeriodTotalTrailRange1)
         ShadowVeryShortPeriodTotalRange3 = ShadowVeryShortPeriodTotalRange2
         ShadowVeryShortPeriodTotalTrailRange3 = ShadowVeryShortPeriodTotalTrailRange2
         ShadowVeryShortPeriodTotalRange2 = ShadowVeryShortPeriodTotalRange1
         ShadowVeryShortPeriodTotalTrailRange2 = ShadowVeryShortPeriodTotalTrailRange1
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (ShadowVeryShort_rangeType == TA_RangeType_Shadows) then
      ShadowVeryShortPeriodTotal(3) = 0
      ShadowVeryShortPeriodTotal(2) = 0
      ShadowVeryShortPeriodTotal(1) = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal(3) = ShadowVeryShortPeriodTotal(3) + merge(abs((inClose((i - 3)) - inOpen((i - 3)))),  &
            merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)),  &
            (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i -  &
            3)))) - inLow((i - 3)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
            TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(2) = ShadowVeryShortPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
            merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
            (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
            TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
            TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      ShadowVeryShortPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i -  &
         2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
         (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
         (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows  &
         == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalTrailRange2 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 2)) -  &
         inOpen((ShadowVeryShortTrailingIdx - 2)))), merge((inHigh((ShadowVeryShortTrailingIdx - 2)) -  &
         inLow((ShadowVeryShortTrailingIdx - 2))), merge(((inHigh((ShadowVeryShortTrailingIdx - 2)) -  &
         merge(inClose((ShadowVeryShortTrailingIdx - 2)), inOpen((ShadowVeryShortTrailingIdx - 2)),  &
         (inClose((ShadowVeryShortTrailingIdx - 2)) >= inOpen((ShadowVeryShortTrailingIdx - 2))))) +  &
         (merge(inOpen((ShadowVeryShortTrailingIdx - 2)), inClose((ShadowVeryShortTrailingIdx - 2)),  &
         (inClose((ShadowVeryShortTrailingIdx - 2)) >= inOpen((ShadowVeryShortTrailingIdx - 2)))) -  &
         inLow((ShadowVeryShortTrailingIdx - 2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
         (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalRange3 = merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) - inLow((i -  &
         3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) +  &
         (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0, dp),  &
         (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows  &
         == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalTrailRange3 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 3)) -  &
         inOpen((ShadowVeryShortTrailingIdx - 3)))), merge((inHigh((ShadowVeryShortTrailingIdx - 3)) -  &
         inLow((ShadowVeryShortTrailingIdx - 3))), merge(((inHigh((ShadowVeryShortTrailingIdx - 3)) -  &
         merge(inClose((ShadowVeryShortTrailingIdx - 3)), inOpen((ShadowVeryShortTrailingIdx - 3)),  &
         (inClose((ShadowVeryShortTrailingIdx - 3)) >= inOpen((ShadowVeryShortTrailingIdx - 3))))) +  &
         (merge(inOpen((ShadowVeryShortTrailingIdx - 3)), inClose((ShadowVeryShortTrailingIdx - 3)),  &
         (inClose((ShadowVeryShortTrailingIdx - 3)) >= inOpen((ShadowVeryShortTrailingIdx - 3)))) -  &
         inLow((ShadowVeryShortTrailingIdx - 3)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
         (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (.not. (inClose((i - 3)) >= inOpen((i - 3))))) + merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i -  &
            2)))))) + merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i - 1)))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, ((((((((((.not. (inClose(i) >= inOpen(i))) .and. ((merge(inOpen((i - 3)), &
               inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(3) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), &
               merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)),  &
               (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i  &
               - 3)))) - inLow((i - 3)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp)))  &
               / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows))))) .and. ((inHigh((i - 3)) -  &
               merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(3) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), &
               merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)),  &
               (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i  &
               - 3)))) - inLow((i - 3)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp)))  &
               / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows))))) .and. ((merge(inOpen((i - 2)),  &
               inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(2) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp)))  &
               / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows))))) .and. ((inHigh((i - 2)) -  &
               merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(2) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp)))  &
               / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows))))) .and. ((((inOpen((i - 1)) < inOpen((i -  &
               2))) .and. (inOpen((i - 1)) < inClose((i - 2)))) .and. (inClose((i - 1)) < inOpen((i - 2)))) .and. (inClose((i -  &
               1)) < inClose((i - 2))))) .and. ((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
               inOpen((i - 1))))) > ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(1) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1))  &
               - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)),  &
               inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_Shadows ==  &
               TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows ==  &
               TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows ==  &
               TA_RangeType_Shadows))))) .and. (inHigh((i - 1)) > inClose((i - 2)))) .and. (inHigh(i) > inHigh((i - 1)))) .and.  &
               (inLow(i) < inLow((i - 1)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         ShadowVeryShortPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
            1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotalTrailRange1 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 1)) -  &
            inOpen((ShadowVeryShortTrailingIdx - 1)))), merge((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
            inLow((ShadowVeryShortTrailingIdx - 1))), merge(((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
            merge(inClose((ShadowVeryShortTrailingIdx - 1)), inOpen((ShadowVeryShortTrailingIdx - 1)),  &
            (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1))))) +  &
            (merge(inOpen((ShadowVeryShortTrailingIdx - 1)), inClose((ShadowVeryShortTrailingIdx - 1)),  &
            (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1)))) -  &
            inLow((ShadowVeryShortTrailingIdx - 1)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
            (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(3) = ShadowVeryShortPeriodTotal(3) + (ShadowVeryShortPeriodTotalRange3 -  &
            ShadowVeryShortPeriodTotalTrailRange3)
         ShadowVeryShortPeriodTotal(2) = ShadowVeryShortPeriodTotal(2) + (ShadowVeryShortPeriodTotalRange2 -  &
            ShadowVeryShortPeriodTotalTrailRange2)
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + (ShadowVeryShortPeriodTotalRange1 -  &
            ShadowVeryShortPeriodTotalTrailRange1)
         ShadowVeryShortPeriodTotalRange3 = ShadowVeryShortPeriodTotalRange2
         ShadowVeryShortPeriodTotalTrailRange3 = ShadowVeryShortPeriodTotalTrailRange2
         ShadowVeryShortPeriodTotalRange2 = ShadowVeryShortPeriodTotalRange1
         ShadowVeryShortPeriodTotalTrailRange2 = ShadowVeryShortPeriodTotalTrailRange1
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      ShadowVeryShortPeriodTotal(3) = 0
      ShadowVeryShortPeriodTotal(2) = 0
      ShadowVeryShortPeriodTotal(1) = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal(3) = ShadowVeryShortPeriodTotal(3) + merge(abs((inClose((i - 3)) - inOpen((i - 3)))),  &
            merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)),  &
            (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i -  &
            3)))) - inLow((i - 3)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
            (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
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
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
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
      ShadowVeryShortPeriodTotalRange3 = merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) - inLow((i -  &
         3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) +  &
         (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0, dp),  &
         (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
         (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalTrailRange3 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 3)) -  &
         inOpen((ShadowVeryShortTrailingIdx - 3)))), merge((inHigh((ShadowVeryShortTrailingIdx - 3)) -  &
         inLow((ShadowVeryShortTrailingIdx - 3))), merge(((inHigh((ShadowVeryShortTrailingIdx - 3)) -  &
         merge(inClose((ShadowVeryShortTrailingIdx - 3)), inOpen((ShadowVeryShortTrailingIdx - 3)),  &
         (inClose((ShadowVeryShortTrailingIdx - 3)) >= inOpen((ShadowVeryShortTrailingIdx - 3))))) +  &
         (merge(inOpen((ShadowVeryShortTrailingIdx - 3)), inClose((ShadowVeryShortTrailingIdx - 3)),  &
         (inClose((ShadowVeryShortTrailingIdx - 3)) >= inOpen((ShadowVeryShortTrailingIdx - 3)))) -  &
         inLow((ShadowVeryShortTrailingIdx - 3)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
         (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (.not. (inClose((i - 3)) >= inOpen((i - 3))))) + merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i -  &
            2)))))) + merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i - 1)))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, ((((((((((.not. (inClose(i) >= inOpen(i))) .and. ((merge(inOpen((i - 3)), &
               inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(3) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), &
               merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)),  &
               (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i  &
               - 3)))) - inLow((i - 3)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody)),  &
               (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowVeryShort_rangeType ==  &
               TA_RangeType_Shadows))))) .and. ((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >=  &
               inOpen((i - 3))))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(3) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3))  &
               - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)),  &
               inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0, dp),  &
               (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows))))) .and. ((merge(inOpen((i - 2)), inClose((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2))) < ((ShadowVeryShort_factor *  &
               merge((ShadowVeryShortPeriodTotal(2) / ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody)),  &
               (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowVeryShort_rangeType ==  &
               TA_RangeType_Shadows))))) .and. ((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(2) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2))  &
               - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)),  &
               inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
               (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows))))) .and. ((((inOpen((i - 1)) < inOpen((i - 2))) .and.  &
               (inOpen((i - 1)) < inClose((i - 2)))) .and. (inClose((i - 1)) < inOpen((i - 2)))) .and. (inClose((i - 1)) <  &
               inClose((i - 2))))) .and. ((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
               inOpen((i - 1))))) > ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(1) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1))  &
               - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)),  &
               inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows))))) .and. (inHigh((i - 1)) > inClose((i - 2)))) .and.  &
               (inHigh(i) > inHigh((i - 1)))) .and. (inLow(i) < inLow((i - 1)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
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
         ShadowVeryShortPeriodTotal(3) = ShadowVeryShortPeriodTotal(3) + (ShadowVeryShortPeriodTotalRange3 -  &
            ShadowVeryShortPeriodTotalTrailRange3)
         ShadowVeryShortPeriodTotal(2) = ShadowVeryShortPeriodTotal(2) + (ShadowVeryShortPeriodTotalRange2 -  &
            ShadowVeryShortPeriodTotalTrailRange2)
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + (ShadowVeryShortPeriodTotalRange1 -  &
            ShadowVeryShortPeriodTotalTrailRange1)
         ShadowVeryShortPeriodTotalRange3 = ShadowVeryShortPeriodTotalRange2
         ShadowVeryShortPeriodTotalTrailRange3 = ShadowVeryShortPeriodTotalTrailRange2
         ShadowVeryShortPeriodTotalRange2 = ShadowVeryShortPeriodTotalRange1
         ShadowVeryShortPeriodTotalTrailRange2 = ShadowVeryShortPeriodTotalTrailRange1
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLCONCEALBABYSWALL

end module ta_func_cdlconcealbabyswall
