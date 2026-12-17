!> Long Line Candle (Pattern Recognition): TA-Lib's TA_CDLLONGLINE,
!> translated from its C source (src/ta_func/ta_CDLLONGLINE.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdllongline
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLLONGLINE_Lookback, TA_CDLLONGLINE

contains

integer function TA_CDLLONGLINE_Lookback() result(ta_ret)
   integer :: BodyLong_avgPeriod
   integer :: ShadowShort_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   ShadowShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowShort)%avgPeriod
   ta_ret = merge(BodyLong_avgPeriod, ShadowShort_avgPeriod, (BodyLong_avgPeriod > ShadowShort_avgPeriod))
   return
end function TA_CDLLONGLINE_Lookback

integer function TA_CDLLONGLINE(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: ShadowPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: BodyTrailingIdx
   integer :: ShadowTrailingIdx
   integer :: lookbackTotal
   integer :: BodyLong_rangeType
   integer :: BodyLong_avgPeriod
   real(dp) :: BodyLong_factor
   integer :: ShadowShort_rangeType
   integer :: ShadowShort_avgPeriod
   real(dp) :: ShadowShort_factor
   ta_ret = 0
   BodyLong_rangeType = TA_Globals%candleSettings(TA_BodyLong)%rangeType
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyLong_factor = TA_Globals%candleSettings(TA_BodyLong)%factor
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
   lookbackTotal = TA_CDLLONGLINE_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if ((BodyLong_rangeType == TA_RangeType_RealBody) .and. (ShadowShort_rangeType == TA_RangeType_Shadows)) then
      BodyPeriodTotal = 0
      BodyTrailingIdx = startIdx - BodyLong_avgPeriod
      ShadowPeriodTotal = 0
      ShadowTrailingIdx = startIdx - ShadowShort_avgPeriod
      i = BodyTrailingIdx
      do while (i < startIdx)
         BodyPeriodTotal = BodyPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowTrailingIdx
      do while (i < startIdx)
         ShadowPeriodTotal = ShadowPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
            (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
         i = i + 1
      end do
      outIdx = 0
      do
         outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, (((abs((inClose(i) -  &
            inOpen(i))) > ((BodyLong_factor * merge((BodyPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
            merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
            (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
            TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)))) .and. ((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) <  &
            ((ShadowShort_factor * merge((ShadowPeriodTotal / ShadowShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
            merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
            (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_Shadows ==  &
            TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows ==  &
            TA_RangeType_RealBody)), (ShadowShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows ==  &
            TA_RangeType_Shadows))))) .and. ((merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i)) <  &
            ((ShadowShort_factor * merge((ShadowPeriodTotal / ShadowShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
            merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
            (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_Shadows ==  &
            TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows ==  &
            TA_RangeType_RealBody)), (ShadowShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows ==  &
            TA_RangeType_Shadows))))))))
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
         ShadowPeriodTotal = ShadowPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
            (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(ShadowTrailingIdx) - inOpen(ShadowTrailingIdx))), merge((inHigh(ShadowTrailingIdx) -  &
            inLow(ShadowTrailingIdx)), merge(((inHigh(ShadowTrailingIdx) - merge(inClose(ShadowTrailingIdx),  &
            inOpen(ShadowTrailingIdx), (inClose(ShadowTrailingIdx) >= inOpen(ShadowTrailingIdx)))) +  &
            (merge(inOpen(ShadowTrailingIdx), inClose(ShadowTrailingIdx), (inClose(ShadowTrailingIdx) >=  &
            inOpen(ShadowTrailingIdx))) - inLow(ShadowTrailingIdx))), real(0, dp), (TA_RangeType_Shadows ==  &
            TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows ==  &
            TA_RangeType_RealBody)))
         i = i + 1
         BodyTrailingIdx = BodyTrailingIdx + 1
         ShadowTrailingIdx = ShadowTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyPeriodTotal = 0
      BodyTrailingIdx = startIdx - BodyLong_avgPeriod
      ShadowPeriodTotal = 0
      ShadowTrailingIdx = startIdx - ShadowShort_avgPeriod
      i = BodyTrailingIdx
      do while (i < startIdx)
         BodyPeriodTotal = BodyPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType ==  &
            TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowTrailingIdx
      do while (i < startIdx)
         ShadowPeriodTotal = ShadowPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowShort_rangeType == TA_RangeType_Shadows)),  &
            (ShadowShort_rangeType == TA_RangeType_HighLow)), (ShadowShort_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      outIdx = 0
      do
         outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, (((abs((inClose(i) -  &
            inOpen(i))) > ((BodyLong_factor * merge((BodyPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
            merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
            (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType ==  &
            TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)), &
            (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType == TA_RangeType_Shadows)))) .and.  &
            ((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) < ((ShadowShort_factor *  &
            merge((ShadowPeriodTotal / ShadowShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowShort_rangeType == TA_RangeType_Shadows)),  &
            (ShadowShort_rangeType == TA_RangeType_HighLow)), (ShadowShort_rangeType == TA_RangeType_RealBody)),  &
            (ShadowShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowShort_rangeType == TA_RangeType_Shadows))))) .and.  &
            ((merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i)) < ((ShadowShort_factor *  &
            merge((ShadowPeriodTotal / ShadowShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowShort_rangeType == TA_RangeType_Shadows)),  &
            (ShadowShort_rangeType == TA_RangeType_HighLow)), (ShadowShort_rangeType == TA_RangeType_RealBody)),  &
            (ShadowShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowShort_rangeType == TA_RangeType_Shadows))))))))
         outIdx = outIdx + 1
         BodyPeriodTotal = BodyPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)),  &
            (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyTrailingIdx) - inOpen(BodyTrailingIdx))), merge((inHigh(BodyTrailingIdx) -  &
            inLow(BodyTrailingIdx)), merge(((inHigh(BodyTrailingIdx) - merge(inClose(BodyTrailingIdx), inOpen(BodyTrailingIdx),  &
            (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx)))) + (merge(inOpen(BodyTrailingIdx), inClose(BodyTrailingIdx),  &
            (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx))) - inLow(BodyTrailingIdx))), real(0, dp), (BodyLong_rangeType  &
            == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
            TA_RangeType_RealBody)))
         ShadowPeriodTotal = ShadowPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowShort_rangeType == TA_RangeType_Shadows)),  &
            (ShadowShort_rangeType == TA_RangeType_HighLow)), (ShadowShort_rangeType == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(ShadowTrailingIdx) - inOpen(ShadowTrailingIdx))), merge((inHigh(ShadowTrailingIdx) -  &
            inLow(ShadowTrailingIdx)), merge(((inHigh(ShadowTrailingIdx) - merge(inClose(ShadowTrailingIdx),  &
            inOpen(ShadowTrailingIdx), (inClose(ShadowTrailingIdx) >= inOpen(ShadowTrailingIdx)))) +  &
            (merge(inOpen(ShadowTrailingIdx), inClose(ShadowTrailingIdx), (inClose(ShadowTrailingIdx) >=  &
            inOpen(ShadowTrailingIdx))) - inLow(ShadowTrailingIdx))), real(0, dp), (ShadowShort_rangeType ==  &
            TA_RangeType_Shadows)), (ShadowShort_rangeType == TA_RangeType_HighLow)), (ShadowShort_rangeType ==  &
            TA_RangeType_RealBody)))
         i = i + 1
         BodyTrailingIdx = BodyTrailingIdx + 1
         ShadowTrailingIdx = ShadowTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLLONGLINE

end module ta_func_cdllongline
