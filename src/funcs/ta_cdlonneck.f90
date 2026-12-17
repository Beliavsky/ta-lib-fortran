!> On-Neck Pattern (Pattern Recognition): TA-Lib's TA_CDLONNECK,
!> translated from its C source (src/ta_func/ta_CDLONNECK.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlonneck
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLONNECK_Lookback, TA_CDLONNECK

contains

integer function TA_CDLONNECK_Lookback() result(ta_ret)
   integer :: BodyLong_avgPeriod
   integer :: Equal_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   Equal_avgPeriod = TA_Globals%candleSettings(TA_Equal)%avgPeriod
   ta_ret = merge(Equal_avgPeriod, BodyLong_avgPeriod, (Equal_avgPeriod > BodyLong_avgPeriod)) + 1
   return
end function TA_CDLONNECK_Lookback

integer function TA_CDLONNECK(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: EqualPeriodTotal
   real(dp) :: BodyLongPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: EqualTrailingIdx
   integer :: BodyLongTrailingIdx
   integer :: lookbackTotal
   integer :: BodyLong_rangeType
   integer :: BodyLong_avgPeriod
   real(dp) :: BodyLong_factor
   integer :: Equal_rangeType
   integer :: Equal_avgPeriod
   real(dp) :: Equal_factor
   ta_ret = 0
   BodyLong_rangeType = TA_Globals%candleSettings(TA_BodyLong)%rangeType
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyLong_factor = TA_Globals%candleSettings(TA_BodyLong)%factor
   Equal_rangeType = TA_Globals%candleSettings(TA_Equal)%rangeType
   Equal_avgPeriod = TA_Globals%candleSettings(TA_Equal)%avgPeriod
   Equal_factor = TA_Globals%candleSettings(TA_Equal)%factor
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   lookbackTotal = TA_CDLONNECK_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if ((BodyLong_rangeType == TA_RangeType_RealBody) .and. (Equal_rangeType == TA_RangeType_HighLow)) then
      EqualPeriodTotal = 0
      EqualTrailingIdx = startIdx - Equal_avgPeriod
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = EqualTrailingIdx
      do while (i < startIdx)
         EqualPeriodTotal = EqualPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i  &
            - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i - 1))))) + merge(1, 0, (inClose(i) >= inOpen(i)))) + merge(1, 0,  &
            (inOpen(i) < inLow((i - 1))))) == 3) then
            outInteger(outIdx) = iand((-100), (-merge(1, 0, (((abs((inClose((i - 1)) - inOpen((i - 1)))) > ((BodyLong_factor *  &
               merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows)))) .and. (inClose(i) <= (inLow((i - 1)) +  &
               ((Equal_factor * merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. (inClose(i) >= (inLow((i - 1)) -  &
               ((Equal_factor * merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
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
         EqualPeriodTotal = EqualPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)) - merge(abs((inClose((EqualTrailingIdx - 1)) -  &
            inOpen((EqualTrailingIdx - 1)))), merge((inHigh((EqualTrailingIdx - 1)) - inLow((EqualTrailingIdx - 1))),  &
            merge(((inHigh((EqualTrailingIdx - 1)) - merge(inClose((EqualTrailingIdx - 1)), inOpen((EqualTrailingIdx - 1)),  &
            (inClose((EqualTrailingIdx - 1)) >= inOpen((EqualTrailingIdx - 1))))) + (merge(inOpen((EqualTrailingIdx - 1)),  &
            inClose((EqualTrailingIdx - 1)), (inClose((EqualTrailingIdx - 1)) >= inOpen((EqualTrailingIdx - 1)))) -  &
            inLow((EqualTrailingIdx - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow  &
            == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)))
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - 1)) -  &
            inOpen((BodyLongTrailingIdx - 1)))), merge((inHigh((BodyLongTrailingIdx - 1)) - inLow((BodyLongTrailingIdx - 1))),  &
            merge(((inHigh((BodyLongTrailingIdx - 1)) - merge(inClose((BodyLongTrailingIdx - 1)), inOpen((BodyLongTrailingIdx -  &
            1)), (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1))))) + (merge(inOpen((BodyLongTrailingIdx  &
            - 1)), inClose((BodyLongTrailingIdx - 1)), (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1))))  &
            - inLow((BodyLongTrailingIdx - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         i = i + 1
         EqualTrailingIdx = EqualTrailingIdx + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      EqualPeriodTotal = 0
      EqualTrailingIdx = startIdx - Equal_avgPeriod
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = EqualTrailingIdx
      do while (i < startIdx)
         EqualPeriodTotal = EqualPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i  &
            - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i - 1))))) + merge(1, 0, (inClose(i) >= inOpen(i)))) + merge(1, 0,  &
            (inOpen(i) < inLow((i - 1))))) == 3) then
            outInteger(outIdx) = iand((-100), (-merge(1, 0, (((abs((inClose((i - 1)) - inOpen((i - 1)))) > ((BodyLong_factor *  &
               merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType ==  &
               TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (BodyLong_rangeType == TA_RangeType_Shadows)))) .and. (inClose(i) <= (inLow((i - 1)) +  &
               ((Equal_factor * merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType ==  &
               TA_RangeType_HighLow)), (Equal_rangeType == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (Equal_rangeType == TA_RangeType_Shadows)))))) .and. (inClose(i) >= (inLow((i - 1)) - ((Equal_factor *  &
               merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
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
         EqualPeriodTotal = EqualPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody)) - merge(abs((inClose((EqualTrailingIdx - 1)) - inOpen((EqualTrailingIdx - 1)))),  &
            merge((inHigh((EqualTrailingIdx - 1)) - inLow((EqualTrailingIdx - 1))), merge(((inHigh((EqualTrailingIdx - 1)) -  &
            merge(inClose((EqualTrailingIdx - 1)), inOpen((EqualTrailingIdx - 1)), (inClose((EqualTrailingIdx - 1)) >=  &
            inOpen((EqualTrailingIdx - 1))))) + (merge(inOpen((EqualTrailingIdx - 1)), inClose((EqualTrailingIdx - 1)),  &
            (inClose((EqualTrailingIdx - 1)) >= inOpen((EqualTrailingIdx - 1)))) - inLow((EqualTrailingIdx - 1)))), real(0, dp),  &
            (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody)))
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - 1)) -  &
            inOpen((BodyLongTrailingIdx - 1)))), merge((inHigh((BodyLongTrailingIdx - 1)) - inLow((BodyLongTrailingIdx - 1))),  &
            merge(((inHigh((BodyLongTrailingIdx - 1)) - merge(inClose((BodyLongTrailingIdx - 1)), inOpen((BodyLongTrailingIdx -  &
            1)), (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1))))) + (merge(inOpen((BodyLongTrailingIdx  &
            - 1)), inClose((BodyLongTrailingIdx - 1)), (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1))))  &
            - inLow((BodyLongTrailingIdx - 1)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType  &
            == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)))
         i = i + 1
         EqualTrailingIdx = EqualTrailingIdx + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLONNECK

end module ta_func_cdlonneck
