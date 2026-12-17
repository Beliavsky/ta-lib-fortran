!> Three-Line Strike (Pattern Recognition): TA-Lib's TA_CDL3LINESTRIKE,
!> translated from its C source (src/ta_func/ta_CDL3LINESTRIKE.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdl3linestrike
use ta_common
use ta_defs
implicit none
private
public :: TA_CDL3LINESTRIKE_Lookback, TA_CDL3LINESTRIKE

contains

integer function TA_CDL3LINESTRIKE_Lookback() result(ta_ret)
   integer :: Near_avgPeriod
   ta_ret = 0
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   ta_ret = Near_avgPeriod + 3
   return
end function TA_CDL3LINESTRIKE_Lookback

integer function TA_CDL3LINESTRIKE(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: NearPeriodTotal(0:4 - 1)
   real(dp) :: NearPeriodTotalRange2
   real(dp) :: NearPeriodTotalTrailRange2
   real(dp) :: NearPeriodTotalRange3
   real(dp) :: NearPeriodTotalTrailRange3
   integer :: i
   integer :: outIdx
   integer :: NearTrailingIdx
   integer :: lookbackTotal
   integer :: Near_rangeType
   integer :: Near_avgPeriod
   real(dp) :: Near_factor
   ta_ret = 0
   Near_rangeType = TA_Globals%candleSettings(TA_Near)%rangeType
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   Near_factor = TA_Globals%candleSettings(TA_Near)%factor
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   lookbackTotal = TA_CDL3LINESTRIKE_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (Near_rangeType == TA_RangeType_RealBody) then
      NearPeriodTotal(3) = 0
      NearPeriodTotal(2) = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal(3) = NearPeriodTotal(3) + merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) -  &
            inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i -  &
            3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         NearPeriodTotal(2) = NearPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      NearPeriodTotalRange3 = merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) - inLow((i - 3))),  &
         merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) +  &
         (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0, dp),  &
         (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
         (TA_RangeType_RealBody == TA_RangeType_RealBody))
      NearPeriodTotalTrailRange3 = merge(abs((inClose((NearTrailingIdx - 3)) - inOpen((NearTrailingIdx - 3)))),  &
         merge((inHigh((NearTrailingIdx - 3)) - inLow((NearTrailingIdx - 3))), merge(((inHigh((NearTrailingIdx - 3)) -  &
         merge(inClose((NearTrailingIdx - 3)), inOpen((NearTrailingIdx - 3)), (inClose((NearTrailingIdx - 3)) >=  &
         inOpen((NearTrailingIdx - 3))))) + (merge(inOpen((NearTrailingIdx - 3)), inClose((NearTrailingIdx - 3)),  &
         (inClose((NearTrailingIdx - 3)) >= inOpen((NearTrailingIdx - 3)))) - inLow((NearTrailingIdx - 3)))), real(0, dp),  &
         (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
         (TA_RangeType_RealBody == TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (merge(1, 0, (inClose((i - 3)) >= inOpen((i - 3)))) == merge(1, 0, (inClose((i - 2)) >= inOpen((i -  &
            2)))))) + merge(1, 0, (merge(1, 0, (inClose((i - 2)) >= inOpen((i - 2)))) == merge(1, 0, (inClose((i - 1)) >=  &
            inOpen((i - 1))))))) + merge(1, 0, (merge(1, 0, (inClose(i) >= inOpen(i))) /= merge(1, 0, (inClose((i - 1)) >=  &
            inOpen((i - 1))))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1)))) * 100), (-merge(1, 0, (((((inOpen((i  &
               - 2)) >= (merge(inOpen((i - 3)), inClose((i - 3)), (inOpen((i - 3)) < inClose((i - 3)))) - ((Near_factor *  &
               merge((NearPeriodTotal(3) / Near_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i -  &
               3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >=  &
               inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i -  &
               3)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
               TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and. (inOpen((i - 2)) <=  &
               (merge(inOpen((i - 3)), inClose((i - 3)), (inOpen((i - 3)) > inClose((i - 3)))) + ((Near_factor *  &
               merge((NearPeriodTotal(3) / Near_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i -  &
               3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >=  &
               inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i -  &
               3)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
               TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows)))))) .and. (inOpen((i - 1)) >=  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inOpen((i - 2)) < inClose((i - 2)))) - ((Near_factor *  &
               merge((NearPeriodTotal(2) / Near_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
               2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
               2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
               TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows)))))) .and. (inOpen((i - 1)) <=  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inOpen((i - 2)) > inClose((i - 2)))) + ((Near_factor *  &
               merge((NearPeriodTotal(2) / Near_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
               2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
               2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
               TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows)))))) .and. ((((((inClose((i - 1)) >=  &
               inOpen((i - 1))) .and. (inClose((i - 1)) > inClose((i - 2)))) .and. (inClose((i - 2)) > inClose((i - 3)))) .and.  &
               (inOpen(i) > inClose((i - 1)))) .and. (inClose(i) < inOpen((i - 3)))) .or. (((((.not. (inClose((i - 1)) >=  &
               inOpen((i - 1)))) .and. (inClose((i - 1)) < inClose((i - 2)))) .and. (inClose((i - 2)) < inClose((i - 3)))) .and.  &
               (inOpen(i) < inClose((i - 1)))) .and. (inClose(i) > inOpen((i - 3)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         NearPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
            merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         NearPeriodTotalTrailRange2 = merge(abs((inClose((NearTrailingIdx - 2)) - inOpen((NearTrailingIdx - 2)))),  &
            merge((inHigh((NearTrailingIdx - 2)) - inLow((NearTrailingIdx - 2))), merge(((inHigh((NearTrailingIdx - 2)) -  &
            merge(inClose((NearTrailingIdx - 2)), inOpen((NearTrailingIdx - 2)), (inClose((NearTrailingIdx - 2)) >=  &
            inOpen((NearTrailingIdx - 2))))) + (merge(inOpen((NearTrailingIdx - 2)), inClose((NearTrailingIdx - 2)),  &
            (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2)))) - inLow((NearTrailingIdx - 2)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         NearPeriodTotal(3) = NearPeriodTotal(3) + (NearPeriodTotalRange3 - NearPeriodTotalTrailRange3)
         NearPeriodTotal(2) = NearPeriodTotal(2) + (NearPeriodTotalRange2 - NearPeriodTotalTrailRange2)
         NearPeriodTotalRange3 = NearPeriodTotalRange2
         NearPeriodTotalTrailRange3 = NearPeriodTotalTrailRange2
         i = i + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (Near_rangeType == TA_RangeType_HighLow) then
      NearPeriodTotal(3) = 0
      NearPeriodTotal(2) = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal(3) = NearPeriodTotal(3) + merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) -  &
            inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i -  &
            3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         NearPeriodTotal(2) = NearPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      NearPeriodTotalRange3 = merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) - inLow((i - 3))),  &
         merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) +  &
         (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0, dp),  &
         (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow  &
         == TA_RangeType_RealBody))
      NearPeriodTotalTrailRange3 = merge(abs((inClose((NearTrailingIdx - 3)) - inOpen((NearTrailingIdx - 3)))),  &
         merge((inHigh((NearTrailingIdx - 3)) - inLow((NearTrailingIdx - 3))), merge(((inHigh((NearTrailingIdx - 3)) -  &
         merge(inClose((NearTrailingIdx - 3)), inOpen((NearTrailingIdx - 3)), (inClose((NearTrailingIdx - 3)) >=  &
         inOpen((NearTrailingIdx - 3))))) + (merge(inOpen((NearTrailingIdx - 3)), inClose((NearTrailingIdx - 3)),  &
         (inClose((NearTrailingIdx - 3)) >= inOpen((NearTrailingIdx - 3)))) - inLow((NearTrailingIdx - 3)))), real(0, dp),  &
         (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow  &
         == TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (merge(1, 0, (inClose((i - 3)) >= inOpen((i - 3)))) == merge(1, 0, (inClose((i - 2)) >= inOpen((i -  &
            2)))))) + merge(1, 0, (merge(1, 0, (inClose((i - 2)) >= inOpen((i - 2)))) == merge(1, 0, (inClose((i - 1)) >=  &
            inOpen((i - 1))))))) + merge(1, 0, (merge(1, 0, (inClose(i) >= inOpen(i))) /= merge(1, 0, (inClose((i - 1)) >=  &
            inOpen((i - 1))))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1)))) * 100), (-merge(1, 0, (((((inOpen((i  &
               - 2)) >= (merge(inOpen((i - 3)), inClose((i - 3)), (inOpen((i - 3)) < inClose((i - 3)))) - ((Near_factor *  &
               merge((NearPeriodTotal(3) / Near_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i -  &
               3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >=  &
               inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i -  &
               3)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. (inOpen((i - 2)) <=  &
               (merge(inOpen((i - 3)), inClose((i - 3)), (inOpen((i - 3)) > inClose((i - 3)))) + ((Near_factor *  &
               merge((NearPeriodTotal(3) / Near_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i -  &
               3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >=  &
               inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i -  &
               3)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. (inOpen((i - 1)) >=  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inOpen((i - 2)) < inClose((i - 2)))) - ((Near_factor *  &
               merge((NearPeriodTotal(2) / Near_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
               2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
               2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. (inOpen((i - 1)) <=  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inOpen((i - 2)) > inClose((i - 2)))) + ((Near_factor *  &
               merge((NearPeriodTotal(2) / Near_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
               2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
               2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. ((((((inClose((i - 1)) >=  &
               inOpen((i - 1))) .and. (inClose((i - 1)) > inClose((i - 2)))) .and. (inClose((i - 2)) > inClose((i - 3)))) .and.  &
               (inOpen(i) > inClose((i - 1)))) .and. (inClose(i) < inOpen((i - 3)))) .or. (((((.not. (inClose((i - 1)) >=  &
               inOpen((i - 1)))) .and. (inClose((i - 1)) < inClose((i - 2)))) .and. (inClose((i - 2)) < inClose((i - 3)))) .and.  &
               (inOpen(i) < inClose((i - 1)))) .and. (inClose(i) > inOpen((i - 3)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         NearPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
            merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         NearPeriodTotalTrailRange2 = merge(abs((inClose((NearTrailingIdx - 2)) - inOpen((NearTrailingIdx - 2)))),  &
            merge((inHigh((NearTrailingIdx - 2)) - inLow((NearTrailingIdx - 2))), merge(((inHigh((NearTrailingIdx - 2)) -  &
            merge(inClose((NearTrailingIdx - 2)), inOpen((NearTrailingIdx - 2)), (inClose((NearTrailingIdx - 2)) >=  &
            inOpen((NearTrailingIdx - 2))))) + (merge(inOpen((NearTrailingIdx - 2)), inClose((NearTrailingIdx - 2)),  &
            (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2)))) - inLow((NearTrailingIdx - 2)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         NearPeriodTotal(3) = NearPeriodTotal(3) + (NearPeriodTotalRange3 - NearPeriodTotalTrailRange3)
         NearPeriodTotal(2) = NearPeriodTotal(2) + (NearPeriodTotalRange2 - NearPeriodTotalTrailRange2)
         NearPeriodTotalRange3 = NearPeriodTotalRange2
         NearPeriodTotalTrailRange3 = NearPeriodTotalTrailRange2
         i = i + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (Near_rangeType == TA_RangeType_Shadows) then
      NearPeriodTotal(3) = 0
      NearPeriodTotal(2) = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal(3) = NearPeriodTotal(3) + merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) -  &
            inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i -  &
            3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0,  &
            dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody))
         NearPeriodTotal(2) = NearPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      NearPeriodTotalRange3 = merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) - inLow((i - 3))),  &
         merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) +  &
         (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0, dp),  &
         (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows  &
         == TA_RangeType_RealBody))
      NearPeriodTotalTrailRange3 = merge(abs((inClose((NearTrailingIdx - 3)) - inOpen((NearTrailingIdx - 3)))),  &
         merge((inHigh((NearTrailingIdx - 3)) - inLow((NearTrailingIdx - 3))), merge(((inHigh((NearTrailingIdx - 3)) -  &
         merge(inClose((NearTrailingIdx - 3)), inOpen((NearTrailingIdx - 3)), (inClose((NearTrailingIdx - 3)) >=  &
         inOpen((NearTrailingIdx - 3))))) + (merge(inOpen((NearTrailingIdx - 3)), inClose((NearTrailingIdx - 3)),  &
         (inClose((NearTrailingIdx - 3)) >= inOpen((NearTrailingIdx - 3)))) - inLow((NearTrailingIdx - 3)))), real(0, dp),  &
         (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows  &
         == TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (merge(1, 0, (inClose((i - 3)) >= inOpen((i - 3)))) == merge(1, 0, (inClose((i - 2)) >= inOpen((i -  &
            2)))))) + merge(1, 0, (merge(1, 0, (inClose((i - 2)) >= inOpen((i - 2)))) == merge(1, 0, (inClose((i - 1)) >=  &
            inOpen((i - 1))))))) + merge(1, 0, (merge(1, 0, (inClose(i) >= inOpen(i))) /= merge(1, 0, (inClose((i - 1)) >=  &
            inOpen((i - 1))))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1)))) * 100), (-merge(1, 0, (((((inOpen((i  &
               - 2)) >= (merge(inOpen((i - 3)), inClose((i - 3)), (inOpen((i - 3)) < inClose((i - 3)))) - ((Near_factor *  &
               merge((NearPeriodTotal(3) / Near_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i -  &
               3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >=  &
               inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i -  &
               3)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows))))) .and. (inOpen((i - 2)) <=  &
               (merge(inOpen((i - 3)), inClose((i - 3)), (inOpen((i - 3)) > inClose((i - 3)))) + ((Near_factor *  &
               merge((NearPeriodTotal(3) / Near_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i -  &
               3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >=  &
               inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i -  &
               3)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows)))))) .and. (inOpen((i - 1)) >=  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inOpen((i - 2)) < inClose((i - 2)))) - ((Near_factor *  &
               merge((NearPeriodTotal(2) / Near_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
               2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
               2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows)))))) .and. (inOpen((i - 1)) <=  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inOpen((i - 2)) > inClose((i - 2)))) + ((Near_factor *  &
               merge((NearPeriodTotal(2) / Near_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
               2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
               2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows)))))) .and. ((((((inClose((i - 1)) >=  &
               inOpen((i - 1))) .and. (inClose((i - 1)) > inClose((i - 2)))) .and. (inClose((i - 2)) > inClose((i - 3)))) .and.  &
               (inOpen(i) > inClose((i - 1)))) .and. (inClose(i) < inOpen((i - 3)))) .or. (((((.not. (inClose((i - 1)) >=  &
               inOpen((i - 1)))) .and. (inClose((i - 1)) < inClose((i - 2)))) .and. (inClose((i - 2)) < inClose((i - 3)))) .and.  &
               (inOpen(i) < inClose((i - 1)))) .and. (inClose(i) > inOpen((i - 3)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         NearPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
            merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody))
         NearPeriodTotalTrailRange2 = merge(abs((inClose((NearTrailingIdx - 2)) - inOpen((NearTrailingIdx - 2)))),  &
            merge((inHigh((NearTrailingIdx - 2)) - inLow((NearTrailingIdx - 2))), merge(((inHigh((NearTrailingIdx - 2)) -  &
            merge(inClose((NearTrailingIdx - 2)), inOpen((NearTrailingIdx - 2)), (inClose((NearTrailingIdx - 2)) >=  &
            inOpen((NearTrailingIdx - 2))))) + (merge(inOpen((NearTrailingIdx - 2)), inClose((NearTrailingIdx - 2)),  &
            (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2)))) - inLow((NearTrailingIdx - 2)))), real(0, dp),  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody))
         NearPeriodTotal(3) = NearPeriodTotal(3) + (NearPeriodTotalRange3 - NearPeriodTotalTrailRange3)
         NearPeriodTotal(2) = NearPeriodTotal(2) + (NearPeriodTotalRange2 - NearPeriodTotalTrailRange2)
         NearPeriodTotalRange3 = NearPeriodTotalRange2
         NearPeriodTotalTrailRange3 = NearPeriodTotalTrailRange2
         i = i + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      NearPeriodTotal(3) = 0
      NearPeriodTotal(2) = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal(3) = NearPeriodTotal(3) + merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) -  &
            inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i -  &
            3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0,  &
            dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody))
         NearPeriodTotal(2) = NearPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      NearPeriodTotalRange3 = merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) - inLow((i - 3))),  &
         merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) +  &
         (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0, dp),  &
         (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
         TA_RangeType_RealBody))
      NearPeriodTotalTrailRange3 = merge(abs((inClose((NearTrailingIdx - 3)) - inOpen((NearTrailingIdx - 3)))),  &
         merge((inHigh((NearTrailingIdx - 3)) - inLow((NearTrailingIdx - 3))), merge(((inHigh((NearTrailingIdx - 3)) -  &
         merge(inClose((NearTrailingIdx - 3)), inOpen((NearTrailingIdx - 3)), (inClose((NearTrailingIdx - 3)) >=  &
         inOpen((NearTrailingIdx - 3))))) + (merge(inOpen((NearTrailingIdx - 3)), inClose((NearTrailingIdx - 3)),  &
         (inClose((NearTrailingIdx - 3)) >= inOpen((NearTrailingIdx - 3)))) - inLow((NearTrailingIdx - 3)))), real(0, dp),  &
         (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
         TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (merge(1, 0, (inClose((i - 3)) >= inOpen((i - 3)))) == merge(1, 0, (inClose((i - 2)) >= inOpen((i -  &
            2)))))) + merge(1, 0, (merge(1, 0, (inClose((i - 2)) >= inOpen((i - 2)))) == merge(1, 0, (inClose((i - 1)) >=  &
            inOpen((i - 1))))))) + merge(1, 0, (merge(1, 0, (inClose(i) >= inOpen(i))) /= merge(1, 0, (inClose((i - 1)) >=  &
            inOpen((i - 1))))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1)))) * 100), (-merge(1, 0, (((((inOpen((i  &
               - 2)) >= (merge(inOpen((i - 3)), inClose((i - 3)), (inOpen((i - 3)) < inClose((i - 3)))) - ((Near_factor *  &
               merge((NearPeriodTotal(3) / Near_avgPeriod), merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i -  &
               3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >=  &
               inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i -  &
               3)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)),  &
               (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType  &
               == TA_RangeType_Shadows))))) .and. (inOpen((i - 2)) <= (merge(inOpen((i - 3)), inClose((i - 3)), (inOpen((i - 3))  &
               > inClose((i - 3)))) + ((Near_factor * merge((NearPeriodTotal(3) / Near_avgPeriod), merge(abs((inClose((i - 3)) -  &
               inOpen((i - 3)))), merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)),  &
               inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i -  &
               3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)),  &
               (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /=  &
               0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType == TA_RangeType_Shadows)))))) .and. (inOpen((i - 1)) >=  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inOpen((i - 2)) < inClose((i - 2)))) - ((Near_factor *  &
               merge((NearPeriodTotal(2) / Near_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
               2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
               2)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)),  &
               (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType  &
               == TA_RangeType_Shadows)))))) .and. (inOpen((i - 1)) <= (merge(inOpen((i - 2)), inClose((i - 2)), (inOpen((i - 2))  &
               > inClose((i - 2)))) + ((Near_factor * merge((NearPeriodTotal(2) / Near_avgPeriod), merge(abs((inClose((i - 2)) -  &
               inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)),  &
               inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i -  &
               2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)),  &
               (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /=  &
               0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType == TA_RangeType_Shadows)))))) .and. ((((((inClose((i - 1)) >=  &
               inOpen((i - 1))) .and. (inClose((i - 1)) > inClose((i - 2)))) .and. (inClose((i - 2)) > inClose((i - 3)))) .and.  &
               (inOpen(i) > inClose((i - 1)))) .and. (inClose(i) < inOpen((i - 3)))) .or. (((((.not. (inClose((i - 1)) >=  &
               inOpen((i - 1)))) .and. (inClose((i - 1)) < inClose((i - 2)))) .and. (inClose((i - 2)) < inClose((i - 3)))) .and.  &
               (inOpen(i) < inClose((i - 1)))) .and. (inClose(i) > inOpen((i - 3)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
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
         NearPeriodTotal(3) = NearPeriodTotal(3) + (NearPeriodTotalRange3 - NearPeriodTotalTrailRange3)
         NearPeriodTotal(2) = NearPeriodTotal(2) + (NearPeriodTotalRange2 - NearPeriodTotalTrailRange2)
         NearPeriodTotalRange3 = NearPeriodTotalRange2
         NearPeriodTotalTrailRange3 = NearPeriodTotalTrailRange2
         i = i + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDL3LINESTRIKE

end module ta_func_cdl3linestrike
