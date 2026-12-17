!> Ladder Bottom (Pattern Recognition): TA-Lib's TA_CDLLADDERBOTTOM,
!> translated from its C source (src/ta_func/ta_CDLLADDERBOTTOM.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlladderbottom
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLLADDERBOTTOM_Lookback, TA_CDLLADDERBOTTOM

contains

integer function TA_CDLLADDERBOTTOM_Lookback() result(ta_ret)
   integer :: ShadowVeryShort_avgPeriod
   ta_ret = 0
   ShadowVeryShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryShort)%avgPeriod
   ta_ret = ShadowVeryShort_avgPeriod + 4
   return
end function TA_CDLLADDERBOTTOM_Lookback

integer function TA_CDLLADDERBOTTOM(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   lookbackTotal = TA_CDLLADDERBOTTOM_Lookback()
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
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (.not. (inClose((i - 4)) >= inOpen((i - 4))))) + merge(1, 0, (.not. (inClose((i - 3)) >= inOpen((i -  &
            3)))))) + merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i - 2)))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((((((((inOpen((i - 4)) > inOpen((i - 3))) .and. (inOpen((i - 3)) >  &
               inOpen((i - 2)))) .and. (inClose((i - 4)) > inClose((i - 3)))) .and. (inClose((i - 3)) > inClose((i - 2)))) .and.  &
               (.not. (inClose((i - 1)) >= inOpen((i - 1))))) .and. ((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) > ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
               1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
               (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
               (TA_RangeType_RealBody == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and. (inClose(i) >= inOpen(i))) .and. (inOpen(i) > inOpen((i  &
               - 1)))) .and. (inClose(i) > inHigh((i - 1)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)) -  &
            merge(abs((inClose((ShadowVeryShortTrailingIdx - 1)) - inOpen((ShadowVeryShortTrailingIdx - 1)))),  &
            merge((inHigh((ShadowVeryShortTrailingIdx - 1)) - inLow((ShadowVeryShortTrailingIdx - 1))),  &
            merge(((inHigh((ShadowVeryShortTrailingIdx - 1)) - merge(inClose((ShadowVeryShortTrailingIdx - 1)),  &
            inOpen((ShadowVeryShortTrailingIdx - 1)), (inClose((ShadowVeryShortTrailingIdx - 1)) >=  &
            inOpen((ShadowVeryShortTrailingIdx - 1))))) + (merge(inOpen((ShadowVeryShortTrailingIdx - 1)),  &
            inClose((ShadowVeryShortTrailingIdx - 1)), (inClose((ShadowVeryShortTrailingIdx - 1)) >=  &
            inOpen((ShadowVeryShortTrailingIdx - 1)))) - inLow((ShadowVeryShortTrailingIdx - 1)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (ShadowVeryShort_rangeType == TA_RangeType_HighLow) then
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (.not. (inClose((i - 4)) >= inOpen((i - 4))))) + merge(1, 0, (.not. (inClose((i - 3)) >= inOpen((i -  &
            3)))))) + merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i - 2)))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((((((((inOpen((i - 4)) > inOpen((i - 3))) .and. (inOpen((i - 3)) >  &
               inOpen((i - 2)))) .and. (inClose((i - 4)) > inClose((i - 3)))) .and. (inClose((i - 3)) > inClose((i - 2)))) .and.  &
               (.not. (inClose((i - 1)) >= inOpen((i - 1))))) .and. ((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) > ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
               1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
               (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. (inClose(i) >= inOpen(i))) .and. (inOpen(i) > inOpen((i -  &
               1)))) .and. (inClose(i) > inHigh((i - 1)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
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
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (ShadowVeryShort_rangeType == TA_RangeType_Shadows) then
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
            TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (.not. (inClose((i - 4)) >= inOpen((i - 4))))) + merge(1, 0, (.not. (inClose((i - 3)) >= inOpen((i -  &
            3)))))) + merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i - 2)))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((((((((inOpen((i - 4)) > inOpen((i - 3))) .and. (inOpen((i - 3)) >  &
               inOpen((i - 2)))) .and. (inClose((i - 4)) > inClose((i - 3)))) .and. (inClose((i - 3)) > inClose((i - 2)))) .and.  &
               (.not. (inClose((i - 1)) >= inOpen((i - 1))))) .and. ((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) > ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
               1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
               (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
               (TA_RangeType_Shadows == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_Shadows == TA_RangeType_Shadows))))) .and. (inClose(i) >= inOpen(i))) .and. (inOpen(i) > inOpen((i -  &
               1)))) .and. (inClose(i) > inHigh((i - 1)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
            TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)) -  &
            merge(abs((inClose((ShadowVeryShortTrailingIdx - 1)) - inOpen((ShadowVeryShortTrailingIdx - 1)))),  &
            merge((inHigh((ShadowVeryShortTrailingIdx - 1)) - inLow((ShadowVeryShortTrailingIdx - 1))),  &
            merge(((inHigh((ShadowVeryShortTrailingIdx - 1)) - merge(inClose((ShadowVeryShortTrailingIdx - 1)),  &
            inOpen((ShadowVeryShortTrailingIdx - 1)), (inClose((ShadowVeryShortTrailingIdx - 1)) >=  &
            inOpen((ShadowVeryShortTrailingIdx - 1))))) + (merge(inOpen((ShadowVeryShortTrailingIdx - 1)),  &
            inClose((ShadowVeryShortTrailingIdx - 1)), (inClose((ShadowVeryShortTrailingIdx - 1)) >=  &
            inOpen((ShadowVeryShortTrailingIdx - 1)))) - inLow((ShadowVeryShortTrailingIdx - 1)))), real(0, dp),  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody)))
         i = i + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
            (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (.not. (inClose((i - 4)) >= inOpen((i - 4))))) + merge(1, 0, (.not. (inClose((i - 3)) >= inOpen((i -  &
            3)))))) + merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i - 2)))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((((((((inOpen((i - 4)) > inOpen((i - 3))) .and. (inOpen((i - 3)) >  &
               inOpen((i - 2)))) .and. (inClose((i - 4)) > inClose((i - 3)))) .and. (inClose((i - 3)) > inClose((i - 2)))) .and.  &
               (.not. (inClose((i - 1)) >= inOpen((i - 1))))) .and. ((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) > ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
               1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
               (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows))))) .and. (inClose(i) >= inOpen(i))) .and. (inOpen(i)  &
               > inOpen((i - 1)))) .and. (inClose(i) > inHigh((i - 1)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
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
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLLADDERBOTTOM

end module ta_func_cdlladderbottom
