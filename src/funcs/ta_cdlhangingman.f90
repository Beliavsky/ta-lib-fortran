!> Hanging Man (Pattern Recognition): TA-Lib's TA_CDLHANGINGMAN,
!> translated from its C source (src/ta_func/ta_CDLHANGINGMAN.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlhangingman
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLHANGINGMAN_Lookback, TA_CDLHANGINGMAN

contains

integer function TA_CDLHANGINGMAN_Lookback() result(ta_ret)
   integer :: BodyShort_avgPeriod
   integer :: Near_avgPeriod
   integer :: ShadowLong_avgPeriod
   integer :: ShadowVeryShort_avgPeriod
   ta_ret = 0
   BodyShort_avgPeriod = TA_Globals%candleSettings(TA_BodyShort)%avgPeriod
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   ShadowLong_avgPeriod = TA_Globals%candleSettings(TA_ShadowLong)%avgPeriod
   ShadowVeryShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryShort)%avgPeriod
   ta_ret = merge(merge(merge(BodyShort_avgPeriod, ShadowLong_avgPeriod, (BodyShort_avgPeriod > ShadowLong_avgPeriod)),  &
      ShadowVeryShort_avgPeriod, (merge(BodyShort_avgPeriod, ShadowLong_avgPeriod, (BodyShort_avgPeriod > ShadowLong_avgPeriod))  &
      > ShadowVeryShort_avgPeriod)), Near_avgPeriod, (merge(merge(BodyShort_avgPeriod, ShadowLong_avgPeriod, (BodyShort_avgPeriod  &
      > ShadowLong_avgPeriod)), ShadowVeryShort_avgPeriod, (merge(BodyShort_avgPeriod, ShadowLong_avgPeriod, (BodyShort_avgPeriod  &
      > ShadowLong_avgPeriod)) > ShadowVeryShort_avgPeriod)) > Near_avgPeriod)) + 1
   return
end function TA_CDLHANGINGMAN_Lookback

integer function TA_CDLHANGINGMAN(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: BodyPeriodTotal
   real(dp) :: ShadowLongPeriodTotal
   real(dp) :: ShadowVeryShortPeriodTotal
   real(dp) :: NearPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: BodyTrailingIdx
   integer :: ShadowLongTrailingIdx
   integer :: ShadowVeryShortTrailingIdx
   integer :: NearTrailingIdx
   integer :: lookbackTotal
   integer :: BodyShort_rangeType
   integer :: BodyShort_avgPeriod
   real(dp) :: BodyShort_factor
   integer :: Near_rangeType
   integer :: Near_avgPeriod
   real(dp) :: Near_factor
   integer :: ShadowLong_rangeType
   integer :: ShadowLong_avgPeriod
   real(dp) :: ShadowLong_factor
   integer :: ShadowVeryShort_rangeType
   integer :: ShadowVeryShort_avgPeriod
   real(dp) :: ShadowVeryShort_factor
   ta_ret = 0
   BodyShort_rangeType = TA_Globals%candleSettings(TA_BodyShort)%rangeType
   BodyShort_avgPeriod = TA_Globals%candleSettings(TA_BodyShort)%avgPeriod
   BodyShort_factor = TA_Globals%candleSettings(TA_BodyShort)%factor
   Near_rangeType = TA_Globals%candleSettings(TA_Near)%rangeType
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   Near_factor = TA_Globals%candleSettings(TA_Near)%factor
   ShadowLong_rangeType = TA_Globals%candleSettings(TA_ShadowLong)%rangeType
   ShadowLong_avgPeriod = TA_Globals%candleSettings(TA_ShadowLong)%avgPeriod
   ShadowLong_factor = TA_Globals%candleSettings(TA_ShadowLong)%factor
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
   lookbackTotal = TA_CDLHANGINGMAN_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if ((((BodyShort_rangeType == TA_RangeType_RealBody) .and. (Near_rangeType == TA_RangeType_HighLow)) .and.  &
      (ShadowLong_rangeType == TA_RangeType_RealBody)) .and. (ShadowVeryShort_rangeType == TA_RangeType_HighLow)) then
      BodyPeriodTotal = 0
      BodyTrailingIdx = startIdx - BodyShort_avgPeriod
      ShadowLongPeriodTotal = 0
      ShadowLongTrailingIdx = startIdx - ShadowLong_avgPeriod
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      NearPeriodTotal = 0
      NearTrailingIdx = (startIdx - 1) - Near_avgPeriod
      i = BodyTrailingIdx
      do while (i < startIdx)
         BodyPeriodTotal = BodyPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowLongTrailingIdx
      do while (i < startIdx)
         ShadowLongPeriodTotal = ShadowLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = NearTrailingIdx
      do while (i < (startIdx - 1))
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         outInteger(outIdx) = iand((-100), (-merge(1, 0, ((((abs((inClose(i) - inOpen(i))) < ((BodyShort_factor *  &
            merge((BodyPeriodTotal / BodyShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)),  &
            (BodyShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows)))) .and.  &
            ((merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i)) > ((ShadowLong_factor *  &
            merge((ShadowLongPeriodTotal / ShadowLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)),  &
            (ShadowLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and.  &
            ((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) < ((ShadowVeryShort_factor *  &
            merge((ShadowVeryShortPeriodTotal / ShadowVeryShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i)  &
            - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)),  &
            (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))  &
            .and. ((inClose(i) >= (inHigh((i - 1)) - ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod),  &
            merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) -  &
            merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i  &
            - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
            TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows))))) .and. (inOpen(i) >= (inHigh((i - 1)) - ((Near_factor * merge((NearPeriodTotal /  &
            Near_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows))))))))))
         outIdx = outIdx + 1
         BodyPeriodTotal = BodyPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyTrailingIdx) - inOpen(BodyTrailingIdx))), merge((inHigh(BodyTrailingIdx) -  &
            inLow(BodyTrailingIdx)), merge(((inHigh(BodyTrailingIdx) - merge(inClose(BodyTrailingIdx), inOpen(BodyTrailingIdx),  &
            (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx)))) + (merge(inOpen(BodyTrailingIdx), inClose(BodyTrailingIdx),  &
            (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx))) - inLow(BodyTrailingIdx))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         ShadowLongPeriodTotal = ShadowLongPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(ShadowLongTrailingIdx) - inOpen(ShadowLongTrailingIdx))), merge((inHigh(ShadowLongTrailingIdx) -  &
            inLow(ShadowLongTrailingIdx)), merge(((inHigh(ShadowLongTrailingIdx) - merge(inClose(ShadowLongTrailingIdx),  &
            inOpen(ShadowLongTrailingIdx), (inClose(ShadowLongTrailingIdx) >= inOpen(ShadowLongTrailingIdx)))) +  &
            (merge(inOpen(ShadowLongTrailingIdx), inClose(ShadowLongTrailingIdx), (inClose(ShadowLongTrailingIdx) >=  &
            inOpen(ShadowLongTrailingIdx))) - inLow(ShadowLongTrailingIdx))), real(0, dp), (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
            TA_RangeType_RealBody)))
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
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i  &
            - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)) - merge(abs((inClose(NearTrailingIdx) - inOpen(NearTrailingIdx))),  &
            merge((inHigh(NearTrailingIdx) - inLow(NearTrailingIdx)), merge(((inHigh(NearTrailingIdx) -  &
            merge(inClose(NearTrailingIdx), inOpen(NearTrailingIdx), (inClose(NearTrailingIdx) >= inOpen(NearTrailingIdx)))) +  &
            (merge(inOpen(NearTrailingIdx), inClose(NearTrailingIdx), (inClose(NearTrailingIdx) >= inOpen(NearTrailingIdx))) -  &
            inLow(NearTrailingIdx))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)))
         i = i + 1
         BodyTrailingIdx = BodyTrailingIdx + 1
         ShadowLongTrailingIdx = ShadowLongTrailingIdx + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyPeriodTotal = 0
      BodyTrailingIdx = startIdx - BodyShort_avgPeriod
      ShadowLongPeriodTotal = 0
      ShadowLongTrailingIdx = startIdx - ShadowLong_avgPeriod
      ShadowVeryShortPeriodTotal = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      NearPeriodTotal = 0
      NearTrailingIdx = (startIdx - 1) - Near_avgPeriod
      i = BodyTrailingIdx
      do while (i < startIdx)
         BodyPeriodTotal = BodyPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType ==  &
            TA_RangeType_HighLow)), (BodyShort_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowLongTrailingIdx
      do while (i < startIdx)
         ShadowLongPeriodTotal = ShadowLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowLong_rangeType == TA_RangeType_Shadows)),  &
            (ShadowLong_rangeType == TA_RangeType_HighLow)), (ShadowLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal = ShadowVeryShortPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_RealBody))
         i = i + 1
      end do
      i = NearTrailingIdx
      do while (i < (startIdx - 1))
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)),  &
            (Near_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         outInteger(outIdx) = iand((-100), (-merge(1, 0, ((((abs((inClose(i) - inOpen(i))) < ((BodyShort_factor *  &
            merge((BodyPeriodTotal / BodyShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)),  &
            (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType == TA_RangeType_RealBody)), (BodyShort_avgPeriod  &
            /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyShort_rangeType == TA_RangeType_Shadows)))) .and. ((merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i)) > ((ShadowLong_factor * merge((ShadowLongPeriodTotal /  &
            ShadowLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
            merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) -  &
            inLow(i))), real(0, dp), (ShadowLong_rangeType == TA_RangeType_Shadows)), (ShadowLong_rangeType ==  &
            TA_RangeType_HighLow)), (ShadowLong_rangeType == TA_RangeType_RealBody)), (ShadowLong_avgPeriod /= 0.0_dp))) /  &
            merge(2.0_dp, 1.0_dp, (ShadowLong_rangeType == TA_RangeType_Shadows))))) .and. ((inHigh(i) - merge(inClose(i),  &
            inOpen(i), (inClose(i) >= inOpen(i)))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal /  &
            ShadowVeryShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
            merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) -  &
            inLow(i))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /=  &
            0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows))))) .and. ((inClose(i) >=  &
            (inHigh((i - 1)) - ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i  &
            - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType ==  &
            TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
            1.0_dp, (Near_rangeType == TA_RangeType_Shadows))))) .and. (inOpen(i) >= (inHigh((i - 1)) - ((Near_factor *  &
            merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType ==  &
            TA_RangeType_Shadows))))))))))
         outIdx = outIdx + 1
         BodyPeriodTotal = BodyPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)),  &
            (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyTrailingIdx) - inOpen(BodyTrailingIdx))), merge((inHigh(BodyTrailingIdx) -  &
            inLow(BodyTrailingIdx)), merge(((inHigh(BodyTrailingIdx) - merge(inClose(BodyTrailingIdx), inOpen(BodyTrailingIdx),  &
            (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx)))) + (merge(inOpen(BodyTrailingIdx), inClose(BodyTrailingIdx),  &
            (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx))) - inLow(BodyTrailingIdx))), real(0, dp), (BodyShort_rangeType  &
            == TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType ==  &
            TA_RangeType_RealBody)))
         ShadowLongPeriodTotal = ShadowLongPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowLong_rangeType == TA_RangeType_Shadows)),  &
            (ShadowLong_rangeType == TA_RangeType_HighLow)), (ShadowLong_rangeType == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(ShadowLongTrailingIdx) - inOpen(ShadowLongTrailingIdx))), merge((inHigh(ShadowLongTrailingIdx) -  &
            inLow(ShadowLongTrailingIdx)), merge(((inHigh(ShadowLongTrailingIdx) - merge(inClose(ShadowLongTrailingIdx),  &
            inOpen(ShadowLongTrailingIdx), (inClose(ShadowLongTrailingIdx) >= inOpen(ShadowLongTrailingIdx)))) +  &
            (merge(inOpen(ShadowLongTrailingIdx), inClose(ShadowLongTrailingIdx), (inClose(ShadowLongTrailingIdx) >=  &
            inOpen(ShadowLongTrailingIdx))) - inLow(ShadowLongTrailingIdx))), real(0, dp), (ShadowLong_rangeType ==  &
            TA_RangeType_Shadows)), (ShadowLong_rangeType == TA_RangeType_HighLow)), (ShadowLong_rangeType ==  &
            TA_RangeType_RealBody)))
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
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i  &
            - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody)) - merge(abs((inClose(NearTrailingIdx) - inOpen(NearTrailingIdx))),  &
            merge((inHigh(NearTrailingIdx) - inLow(NearTrailingIdx)), merge(((inHigh(NearTrailingIdx) -  &
            merge(inClose(NearTrailingIdx), inOpen(NearTrailingIdx), (inClose(NearTrailingIdx) >= inOpen(NearTrailingIdx)))) +  &
            (merge(inOpen(NearTrailingIdx), inClose(NearTrailingIdx), (inClose(NearTrailingIdx) >= inOpen(NearTrailingIdx))) -  &
            inLow(NearTrailingIdx))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType ==  &
            TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)))
         i = i + 1
         BodyTrailingIdx = BodyTrailingIdx + 1
         ShadowLongTrailingIdx = ShadowLongTrailingIdx + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLHANGINGMAN

end module ta_func_cdlhangingman
