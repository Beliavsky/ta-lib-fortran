!> Counterattack (Pattern Recognition): TA-Lib's TA_CDLCOUNTERATTACK,
!> translated from its C source (src/ta_func/ta_CDLCOUNTERATTACK.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlcounterattack
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLCOUNTERATTACK_Lookback, TA_CDLCOUNTERATTACK

contains

integer function TA_CDLCOUNTERATTACK_Lookback() result(ta_ret)
   integer :: BodyLong_avgPeriod
   integer :: Equal_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   Equal_avgPeriod = TA_Globals%candleSettings(TA_Equal)%avgPeriod
   ta_ret = merge(Equal_avgPeriod, BodyLong_avgPeriod, (Equal_avgPeriod > BodyLong_avgPeriod)) + 1
   return
end function TA_CDLCOUNTERATTACK_Lookback

integer function TA_CDLCOUNTERATTACK(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: BodyLongPeriodTotal(0:2 - 1)
   real(dp) :: BodyLongPeriodTotalRange0
   real(dp) :: BodyLongPeriodTotalTrailRange0
   real(dp) :: BodyLongPeriodTotalRange1
   real(dp) :: BodyLongPeriodTotalTrailRange1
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
   lookbackTotal = TA_CDLCOUNTERATTACK_Lookback()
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
      BodyLongPeriodTotal(1) = 0
      BodyLongPeriodTotal(0) = 0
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
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
            1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
            inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
            1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         BodyLongPeriodTotal(0) = BodyLongPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      BodyLongPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
         merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
         (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
         (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
         (TA_RangeType_RealBody == TA_RangeType_RealBody))
      BodyLongPeriodTotalTrailRange1 = merge(abs((inClose((BodyLongTrailingIdx - 1)) - inOpen((BodyLongTrailingIdx - 1)))),  &
         merge((inHigh((BodyLongTrailingIdx - 1)) - inLow((BodyLongTrailingIdx - 1))), merge(((inHigh((BodyLongTrailingIdx - 1))  &
         - merge(inClose((BodyLongTrailingIdx - 1)), inOpen((BodyLongTrailingIdx - 1)), (inClose((BodyLongTrailingIdx - 1)) >=  &
         inOpen((BodyLongTrailingIdx - 1))))) + (merge(inOpen((BodyLongTrailingIdx - 1)), inClose((BodyLongTrailingIdx - 1)),  &
         (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1)))) - inLow((BodyLongTrailingIdx - 1)))), real(0,  &
         dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
         (TA_RangeType_RealBody == TA_RangeType_RealBody))
      do
         outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, (((((merge(1, 0, (inClose((i  &
            - 1)) >= inOpen((i - 1)))) /= merge(1, 0, (inClose(i) >= inOpen(i)))) .and. (abs((inClose((i - 1)) - inOpen((i -  &
            1)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal(1) / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) -  &
            inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)),  &
            inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i -  &
            1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)),  &
            (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and.  &
            (abs((inClose(i) - inOpen(i))) > ((BodyLong_factor * merge((BodyLongPeriodTotal(0) / BodyLong_avgPeriod),  &
            merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i),  &
            (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and. (inClose(i) <= (inClose((i - 1)) + ((Equal_factor *  &
            merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. (inClose(i) >= (inClose((i - 1)) - ((Equal_factor *  &
            merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)))))))))
         outIdx = outIdx + 1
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
         BodyLongPeriodTotalRange0 = merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
            merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) -  &
            inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         BodyLongPeriodTotalTrailRange0 = merge(abs((inClose(BodyLongTrailingIdx) - inOpen(BodyLongTrailingIdx))),  &
            merge((inHigh(BodyLongTrailingIdx) - inLow(BodyLongTrailingIdx)), merge(((inHigh(BodyLongTrailingIdx) -  &
            merge(inClose(BodyLongTrailingIdx), inOpen(BodyLongTrailingIdx), (inClose(BodyLongTrailingIdx) >=  &
            inOpen(BodyLongTrailingIdx)))) + (merge(inOpen(BodyLongTrailingIdx), inClose(BodyLongTrailingIdx),  &
            (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx))) - inLow(BodyLongTrailingIdx))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + (BodyLongPeriodTotalRange1 - BodyLongPeriodTotalTrailRange1)
         BodyLongPeriodTotal(0) = BodyLongPeriodTotal(0) + (BodyLongPeriodTotalRange0 - BodyLongPeriodTotalTrailRange0)
         BodyLongPeriodTotalRange1 = BodyLongPeriodTotalRange0
         BodyLongPeriodTotalTrailRange1 = BodyLongPeriodTotalTrailRange0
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
      BodyLongPeriodTotal(1) = 0
      BodyLongPeriodTotal(0) = 0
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
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
            1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
            inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
            1)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody))
         BodyLongPeriodTotal(0) = BodyLongPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)),  &
            (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      BodyLongPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
         merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
         (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
         (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
         TA_RangeType_RealBody))
      BodyLongPeriodTotalTrailRange1 = merge(abs((inClose((BodyLongTrailingIdx - 1)) - inOpen((BodyLongTrailingIdx - 1)))),  &
         merge((inHigh((BodyLongTrailingIdx - 1)) - inLow((BodyLongTrailingIdx - 1))), merge(((inHigh((BodyLongTrailingIdx - 1))  &
         - merge(inClose((BodyLongTrailingIdx - 1)), inOpen((BodyLongTrailingIdx - 1)), (inClose((BodyLongTrailingIdx - 1)) >=  &
         inOpen((BodyLongTrailingIdx - 1))))) + (merge(inOpen((BodyLongTrailingIdx - 1)), inClose((BodyLongTrailingIdx - 1)),  &
         (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1)))) - inLow((BodyLongTrailingIdx - 1)))), real(0,  &
         dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType  &
         == TA_RangeType_RealBody))
      do
         outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, (((((merge(1, 0, (inClose((i  &
            - 1)) >= inOpen((i - 1)))) /= merge(1, 0, (inClose(i) >= inOpen(i)))) .and. (abs((inClose((i - 1)) - inOpen((i -  &
            1)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal(1) / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) -  &
            inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)),  &
            inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i -  &
            1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)),  &
            (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)), (BodyLong_avgPeriod /=  &
            0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType == TA_RangeType_Shadows))))) .and. (abs((inClose(i) -  &
            inOpen(i))) > ((BodyLong_factor * merge((BodyLongPeriodTotal(0) / BodyLong_avgPeriod), merge(abs((inClose(i) -  &
            inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >=  &
            inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
            (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
            TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType ==  &
            TA_RangeType_Shadows))))) .and. (inClose(i) <= (inClose((i - 1)) + ((Equal_factor * merge((EqualPeriodTotal /  &
            Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Equal_rangeType ==  &
            TA_RangeType_Shadows)))))) .and. (inClose(i) >= (inClose((i - 1)) - ((Equal_factor * merge((EqualPeriodTotal /  &
            Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Equal_rangeType ==  &
            TA_RangeType_Shadows)))))))))
         outIdx = outIdx + 1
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
         BodyLongPeriodTotalRange0 = merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
            merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) -  &
            inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), &
            (BodyLong_rangeType == TA_RangeType_RealBody))
         BodyLongPeriodTotalTrailRange0 = merge(abs((inClose(BodyLongTrailingIdx) - inOpen(BodyLongTrailingIdx))),  &
            merge((inHigh(BodyLongTrailingIdx) - inLow(BodyLongTrailingIdx)), merge(((inHigh(BodyLongTrailingIdx) -  &
            merge(inClose(BodyLongTrailingIdx), inOpen(BodyLongTrailingIdx), (inClose(BodyLongTrailingIdx) >=  &
            inOpen(BodyLongTrailingIdx)))) + (merge(inOpen(BodyLongTrailingIdx), inClose(BodyLongTrailingIdx),  &
            (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx))) - inLow(BodyLongTrailingIdx))), real(0, dp),  &
            (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
            TA_RangeType_RealBody))
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + (BodyLongPeriodTotalRange1 - BodyLongPeriodTotalTrailRange1)
         BodyLongPeriodTotal(0) = BodyLongPeriodTotal(0) + (BodyLongPeriodTotalRange0 - BodyLongPeriodTotalTrailRange0)
         BodyLongPeriodTotalRange1 = BodyLongPeriodTotalRange0
         BodyLongPeriodTotalTrailRange1 = BodyLongPeriodTotalTrailRange0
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
end function TA_CDLCOUNTERATTACK

end module ta_func_cdlcounterattack
