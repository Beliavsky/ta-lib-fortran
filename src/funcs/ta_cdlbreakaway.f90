!> Breakaway (Pattern Recognition): TA-Lib's TA_CDLBREAKAWAY,
!> translated from its C source (src/ta_func/ta_CDLBREAKAWAY.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlbreakaway
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLBREAKAWAY_Lookback, TA_CDLBREAKAWAY

contains

integer function TA_CDLBREAKAWAY_Lookback() result(ta_ret)
   integer :: BodyLong_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   ta_ret = BodyLong_avgPeriod + 4
   return
end function TA_CDLBREAKAWAY_Lookback

integer function TA_CDLBREAKAWAY(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   integer :: i
   integer :: outIdx
   integer :: BodyLongTrailingIdx
   integer :: lookbackTotal
   integer :: BodyLong_rangeType
   integer :: BodyLong_avgPeriod
   real(dp) :: BodyLong_factor
   ta_ret = 0
   BodyLong_rangeType = TA_Globals%candleSettings(TA_BodyLong)%rangeType
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyLong_factor = TA_Globals%candleSettings(TA_BodyLong)%factor
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   lookbackTotal = TA_CDLBREAKAWAY_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (BodyLong_rangeType == TA_RangeType_RealBody) then
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose((i - 4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) -  &
            inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i - 4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i -  &
            4))))) + (merge(inOpen((i - 4)), inClose((i - 4)), (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (merge(1, 0, (inClose((i - 4)) >= inOpen((i - 4)))) == merge(1, 0, (inClose((i - 3)) >= inOpen((i -  &
            3)))))) + merge(1, 0, (merge(1, 0, (inClose((i - 3)) >= inOpen((i - 3)))) == merge(1, 0, (inClose((i - 1)) >=  &
            inOpen((i - 1))))))) + merge(1, 0, (merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) /= merge(1, 0, (inClose(i) >=  &
            inOpen(i)))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, ((abs((inClose((i - 4)) -  &
               inOpen((i - 4)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i -  &
               4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) - inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i -  &
               4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i - 4))))) + (merge(inOpen((i - 4)), inClose((i - 4)),  &
               (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0, dp), (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)))) .and. (((((((((.not. (inClose((i - 4)) >= inOpen((i - 4)))) .and. ((((inOpen((i - 3)) <  &
               inOpen((i - 4))) .and. (inOpen((i - 3)) < inClose((i - 4)))) .and. (inClose((i - 3)) < inOpen((i - 4)))) .and.  &
               (inClose((i - 3)) < inClose((i - 4))))) .and. (inHigh((i - 2)) < inHigh((i - 3)))) .and. (inLow((i - 2)) <  &
               inLow((i - 3)))) .and. (inHigh((i - 1)) < inHigh((i - 2)))) .and. (inLow((i - 1)) < inLow((i - 2)))) .and.  &
               (inClose(i) > inOpen((i - 3)))) .and. (inClose(i) < inClose((i - 4)))) .or. ((((((((inClose((i - 4)) >= inOpen((i  &
               - 4))) .and. ((((inOpen((i - 3)) > inOpen((i - 4))) .and. (inOpen((i - 3)) > inClose((i - 4)))) .and. (inClose((i  &
               - 3)) > inOpen((i - 4)))) .and. (inClose((i - 3)) > inClose((i - 4))))) .and. (inHigh((i - 2)) > inHigh((i - 3))))  &
               .and. (inLow((i - 2)) > inLow((i - 3)))) .and. (inHigh((i - 1)) > inHigh((i - 2)))) .and. (inLow((i - 1)) >  &
               inLow((i - 2)))) .and. (inClose(i) < inOpen((i - 3)))) .and. (inClose(i) > inClose((i - 4)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) -  &
            inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i - 4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i -  &
            4))))) + (merge(inOpen((i - 4)), inClose((i - 4)), (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - 4)) -  &
            inOpen((BodyLongTrailingIdx - 4)))), merge((inHigh((BodyLongTrailingIdx - 4)) - inLow((BodyLongTrailingIdx - 4))),  &
            merge(((inHigh((BodyLongTrailingIdx - 4)) - merge(inClose((BodyLongTrailingIdx - 4)), inOpen((BodyLongTrailingIdx -  &
            4)), (inClose((BodyLongTrailingIdx - 4)) >= inOpen((BodyLongTrailingIdx - 4))))) + (merge(inOpen((BodyLongTrailingIdx  &
            - 4)), inClose((BodyLongTrailingIdx - 4)), (inClose((BodyLongTrailingIdx - 4)) >= inOpen((BodyLongTrailingIdx - 4))))  &
            - inLow((BodyLongTrailingIdx - 4)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (BodyLong_rangeType == TA_RangeType_HighLow) then
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose((i - 4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) -  &
            inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i - 4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i -  &
            4))))) + (merge(inOpen((i - 4)), inClose((i - 4)), (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (merge(1, 0, (inClose((i - 4)) >= inOpen((i - 4)))) == merge(1, 0, (inClose((i - 3)) >= inOpen((i -  &
            3)))))) + merge(1, 0, (merge(1, 0, (inClose((i - 3)) >= inOpen((i - 3)))) == merge(1, 0, (inClose((i - 1)) >=  &
            inOpen((i - 1))))))) + merge(1, 0, (merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) /= merge(1, 0, (inClose(i) >=  &
            inOpen(i)))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, ((abs((inClose((i - 4)) -  &
               inOpen((i - 4)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i -  &
               4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) - inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i -  &
               4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i - 4))))) + (merge(inOpen((i - 4)), inClose((i - 4)),  &
               (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0, dp), (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)))) .and. (((((((((.not. (inClose((i - 4)) >= inOpen((i - 4)))) .and. ((((inOpen((i - 3)) <  &
               inOpen((i - 4))) .and. (inOpen((i - 3)) < inClose((i - 4)))) .and. (inClose((i - 3)) < inOpen((i - 4)))) .and.  &
               (inClose((i - 3)) < inClose((i - 4))))) .and. (inHigh((i - 2)) < inHigh((i - 3)))) .and. (inLow((i - 2)) <  &
               inLow((i - 3)))) .and. (inHigh((i - 1)) < inHigh((i - 2)))) .and. (inLow((i - 1)) < inLow((i - 2)))) .and.  &
               (inClose(i) > inOpen((i - 3)))) .and. (inClose(i) < inClose((i - 4)))) .or. ((((((((inClose((i - 4)) >= inOpen((i  &
               - 4))) .and. ((((inOpen((i - 3)) > inOpen((i - 4))) .and. (inOpen((i - 3)) > inClose((i - 4)))) .and. (inClose((i  &
               - 3)) > inOpen((i - 4)))) .and. (inClose((i - 3)) > inClose((i - 4))))) .and. (inHigh((i - 2)) > inHigh((i - 3))))  &
               .and. (inLow((i - 2)) > inLow((i - 3)))) .and. (inHigh((i - 1)) > inHigh((i - 2)))) .and. (inLow((i - 1)) >  &
               inLow((i - 2)))) .and. (inClose(i) < inOpen((i - 3)))) .and. (inClose(i) > inClose((i - 4)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) -  &
            inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i - 4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i -  &
            4))))) + (merge(inOpen((i - 4)), inClose((i - 4)), (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - 4)) -  &
            inOpen((BodyLongTrailingIdx - 4)))), merge((inHigh((BodyLongTrailingIdx - 4)) - inLow((BodyLongTrailingIdx - 4))),  &
            merge(((inHigh((BodyLongTrailingIdx - 4)) - merge(inClose((BodyLongTrailingIdx - 4)), inOpen((BodyLongTrailingIdx -  &
            4)), (inClose((BodyLongTrailingIdx - 4)) >= inOpen((BodyLongTrailingIdx - 4))))) + (merge(inOpen((BodyLongTrailingIdx  &
            - 4)), inClose((BodyLongTrailingIdx - 4)), (inClose((BodyLongTrailingIdx - 4)) >= inOpen((BodyLongTrailingIdx - 4))))  &
            - inLow((BodyLongTrailingIdx - 4)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (BodyLong_rangeType == TA_RangeType_Shadows) then
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose((i - 4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) -  &
            inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i - 4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i -  &
            4))))) + (merge(inOpen((i - 4)), inClose((i - 4)), (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0,  &
            dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (merge(1, 0, (inClose((i - 4)) >= inOpen((i - 4)))) == merge(1, 0, (inClose((i - 3)) >= inOpen((i -  &
            3)))))) + merge(1, 0, (merge(1, 0, (inClose((i - 3)) >= inOpen((i - 3)))) == merge(1, 0, (inClose((i - 1)) >=  &
            inOpen((i - 1))))))) + merge(1, 0, (merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) /= merge(1, 0, (inClose(i) >=  &
            inOpen(i)))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, ((abs((inClose((i - 4)) -  &
               inOpen((i - 4)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i -  &
               4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) - inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i -  &
               4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i - 4))))) + (merge(inOpen((i - 4)), inClose((i - 4)),  &
               (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0, dp), (TA_RangeType_Shadows ==  &
               TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows ==  &
               TA_RangeType_Shadows)))) .and. (((((((((.not. (inClose((i - 4)) >= inOpen((i - 4)))) .and. ((((inOpen((i - 3)) <  &
               inOpen((i - 4))) .and. (inOpen((i - 3)) < inClose((i - 4)))) .and. (inClose((i - 3)) < inOpen((i - 4)))) .and.  &
               (inClose((i - 3)) < inClose((i - 4))))) .and. (inHigh((i - 2)) < inHigh((i - 3)))) .and. (inLow((i - 2)) <  &
               inLow((i - 3)))) .and. (inHigh((i - 1)) < inHigh((i - 2)))) .and. (inLow((i - 1)) < inLow((i - 2)))) .and.  &
               (inClose(i) > inOpen((i - 3)))) .and. (inClose(i) < inClose((i - 4)))) .or. ((((((((inClose((i - 4)) >= inOpen((i  &
               - 4))) .and. ((((inOpen((i - 3)) > inOpen((i - 4))) .and. (inOpen((i - 3)) > inClose((i - 4)))) .and. (inClose((i  &
               - 3)) > inOpen((i - 4)))) .and. (inClose((i - 3)) > inClose((i - 4))))) .and. (inHigh((i - 2)) > inHigh((i - 3))))  &
               .and. (inLow((i - 2)) > inLow((i - 3)))) .and. (inHigh((i - 1)) > inHigh((i - 2)))) .and. (inLow((i - 1)) >  &
               inLow((i - 2)))) .and. (inClose(i) < inOpen((i - 3)))) .and. (inClose(i) > inClose((i - 4)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) -  &
            inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i - 4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i -  &
            4))))) + (merge(inOpen((i - 4)), inClose((i - 4)), (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0,  &
            dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - 4)) -  &
            inOpen((BodyLongTrailingIdx - 4)))), merge((inHigh((BodyLongTrailingIdx - 4)) - inLow((BodyLongTrailingIdx - 4))),  &
            merge(((inHigh((BodyLongTrailingIdx - 4)) - merge(inClose((BodyLongTrailingIdx - 4)), inOpen((BodyLongTrailingIdx -  &
            4)), (inClose((BodyLongTrailingIdx - 4)) >= inOpen((BodyLongTrailingIdx - 4))))) + (merge(inOpen((BodyLongTrailingIdx  &
            - 4)), inClose((BodyLongTrailingIdx - 4)), (inClose((BodyLongTrailingIdx - 4)) >= inOpen((BodyLongTrailingIdx - 4))))  &
            - inLow((BodyLongTrailingIdx - 4)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
            (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose((i - 4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) -  &
            inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i - 4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i -  &
            4))))) + (merge(inOpen((i - 4)), inClose((i - 4)), (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0,  &
            dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (merge(1, 0, (inClose((i - 4)) >= inOpen((i - 4)))) == merge(1, 0, (inClose((i - 3)) >= inOpen((i -  &
            3)))))) + merge(1, 0, (merge(1, 0, (inClose((i - 3)) >= inOpen((i - 3)))) == merge(1, 0, (inClose((i - 1)) >=  &
            inOpen((i - 1))))))) + merge(1, 0, (merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) /= merge(1, 0, (inClose(i) >=  &
            inOpen(i)))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, ((abs((inClose((i - 4)) -  &
               inOpen((i - 4)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i -  &
               4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) - inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i -  &
               4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i - 4))))) + (merge(inOpen((i - 4)), inClose((i - 4)),  &
               (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0, dp), (BodyLong_rangeType ==  &
               TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType ==  &
               TA_RangeType_Shadows)))) .and. (((((((((.not. (inClose((i - 4)) >= inOpen((i - 4)))) .and. ((((inOpen((i - 3)) <  &
               inOpen((i - 4))) .and. (inOpen((i - 3)) < inClose((i - 4)))) .and. (inClose((i - 3)) < inOpen((i - 4)))) .and.  &
               (inClose((i - 3)) < inClose((i - 4))))) .and. (inHigh((i - 2)) < inHigh((i - 3)))) .and. (inLow((i - 2)) <  &
               inLow((i - 3)))) .and. (inHigh((i - 1)) < inHigh((i - 2)))) .and. (inLow((i - 1)) < inLow((i - 2)))) .and.  &
               (inClose(i) > inOpen((i - 3)))) .and. (inClose(i) < inClose((i - 4)))) .or. ((((((((inClose((i - 4)) >= inOpen((i  &
               - 4))) .and. ((((inOpen((i - 3)) > inOpen((i - 4))) .and. (inOpen((i - 3)) > inClose((i - 4)))) .and. (inClose((i  &
               - 3)) > inOpen((i - 4)))) .and. (inClose((i - 3)) > inClose((i - 4))))) .and. (inHigh((i - 2)) > inHigh((i - 3))))  &
               .and. (inLow((i - 2)) > inLow((i - 3)))) .and. (inHigh((i - 1)) > inHigh((i - 2)))) .and. (inLow((i - 1)) >  &
               inLow((i - 2)))) .and. (inClose(i) < inOpen((i - 3)))) .and. (inClose(i) > inClose((i - 4)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) -  &
            inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i - 4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i -  &
            4))))) + (merge(inOpen((i - 4)), inClose((i - 4)), (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0,  &
            dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - 4)) -  &
            inOpen((BodyLongTrailingIdx - 4)))), merge((inHigh((BodyLongTrailingIdx - 4)) - inLow((BodyLongTrailingIdx - 4))),  &
            merge(((inHigh((BodyLongTrailingIdx - 4)) - merge(inClose((BodyLongTrailingIdx - 4)), inOpen((BodyLongTrailingIdx -  &
            4)), (inClose((BodyLongTrailingIdx - 4)) >= inOpen((BodyLongTrailingIdx - 4))))) + (merge(inOpen((BodyLongTrailingIdx  &
            - 4)), inClose((BodyLongTrailingIdx - 4)), (inClose((BodyLongTrailingIdx - 4)) >= inOpen((BodyLongTrailingIdx - 4))))  &
            - inLow((BodyLongTrailingIdx - 4)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType  &
            == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLBREAKAWAY

end module ta_func_cdlbreakaway
