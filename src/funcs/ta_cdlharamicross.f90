!> Harami Cross Pattern (Pattern Recognition): TA-Lib's TA_CDLHARAMICROSS,
!> translated from its C source (src/ta_func/ta_CDLHARAMICROSS.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlharamicross
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLHARAMICROSS_Lookback, TA_CDLHARAMICROSS

contains

integer function TA_CDLHARAMICROSS_Lookback() result(ta_ret)
   integer :: BodyDoji_avgPeriod
   integer :: BodyLong_avgPeriod
   ta_ret = 0
   BodyDoji_avgPeriod = TA_Globals%candleSettings(TA_BodyDoji)%avgPeriod
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   ta_ret = merge(BodyDoji_avgPeriod, BodyLong_avgPeriod, (BodyDoji_avgPeriod > BodyLong_avgPeriod)) + 1
   return
end function TA_CDLHARAMICROSS_Lookback

integer function TA_CDLHARAMICROSS(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: BodyDojiPeriodTotal
   real(dp) :: BodyLongPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: BodyDojiTrailingIdx
   integer :: BodyLongTrailingIdx
   integer :: lookbackTotal
   integer :: BodyDoji_rangeType
   integer :: BodyDoji_avgPeriod
   real(dp) :: BodyDoji_factor
   integer :: BodyLong_rangeType
   integer :: BodyLong_avgPeriod
   real(dp) :: BodyLong_factor
   ta_ret = 0
   BodyDoji_rangeType = TA_Globals%candleSettings(TA_BodyDoji)%rangeType
   BodyDoji_avgPeriod = TA_Globals%candleSettings(TA_BodyDoji)%avgPeriod
   BodyDoji_factor = TA_Globals%candleSettings(TA_BodyDoji)%factor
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
   lookbackTotal = TA_CDLHARAMICROSS_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if ((BodyDoji_rangeType == TA_RangeType_HighLow) .and. (BodyLong_rangeType == TA_RangeType_RealBody)) then
      BodyLongPeriodTotal = 0
      BodyDojiPeriodTotal = 0
      BodyLongTrailingIdx = (startIdx - 1) - BodyLong_avgPeriod
      BodyDojiTrailingIdx = startIdx - BodyDoji_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < (startIdx - 1))
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyDojiTrailingIdx
      do while (i < startIdx)
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if ((merge(1, 0, (abs((inClose((i - 1)) - inOpen((i - 1)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal /  &
            BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows))))) + merge(1, 0, (abs((inClose(i) - inOpen(i))) <= ((BodyDoji_factor  &
            * merge((BodyDojiPeriodTotal / BodyDoji_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)),  &
            (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) == 2)  &
            then
            outInteger(outIdx) = ieor(((-merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1))))) * 100), iand(ieor(iand(((-merge(1, &
               (-1), (inClose((i - 1)) >= inOpen((i - 1))))) * 80), (-merge(1, 0, ((((inClose(i) <= inClose((i - 1))) .or.  &
               (inClose(i) <= inOpen((i - 1)))) .and. ((inOpen(i) <= inClose((i - 1))) .or. (inOpen(i) <= inOpen((i - 1)))))  &
               .and. (((inClose(i) >= inClose((i - 1))) .or. (inClose(i) >= inOpen((i - 1)))) .and. ((inOpen(i) >= inClose((i -  &
               1))) .or. (inOpen(i) >= inOpen((i - 1))))))))), ((-merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1))))) * 100)),  &
               (merge(1, 0, (((((inClose(i) < inClose((i - 1))) .or. (inClose(i) < inOpen((i - 1)))) .and. ((inOpen(i) <  &
               inClose((i - 1))) .or. (inOpen(i) < inOpen((i - 1))))) .and. ((inClose(i) > inClose((i - 1))) .or. (inClose(i) >  &
               inOpen((i - 1))))) .and. ((inOpen(i) > inClose((i - 1))) .or. (inOpen(i) > inOpen((i - 1)))))) - 1)))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose(BodyLongTrailingIdx) -  &
            inOpen(BodyLongTrailingIdx))), merge((inHigh(BodyLongTrailingIdx) - inLow(BodyLongTrailingIdx)),  &
            merge(((inHigh(BodyLongTrailingIdx) - merge(inClose(BodyLongTrailingIdx), inOpen(BodyLongTrailingIdx),  &
            (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx)))) + (merge(inOpen(BodyLongTrailingIdx),  &
            inClose(BodyLongTrailingIdx), (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx))) -  &
            inLow(BodyLongTrailingIdx))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
            == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyDojiTrailingIdx) - inOpen(BodyDojiTrailingIdx))), merge((inHigh(BodyDojiTrailingIdx) -  &
            inLow(BodyDojiTrailingIdx)), merge(((inHigh(BodyDojiTrailingIdx) - merge(inClose(BodyDojiTrailingIdx),  &
            inOpen(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >= inOpen(BodyDojiTrailingIdx)))) +  &
            (merge(inOpen(BodyDojiTrailingIdx), inClose(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >=  &
            inOpen(BodyDojiTrailingIdx))) - inLow(BodyDojiTrailingIdx))), real(0, dp), (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
            TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         BodyDojiTrailingIdx = BodyDojiTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyLongPeriodTotal = 0
      BodyDojiPeriodTotal = 0
      BodyLongTrailingIdx = (startIdx - 1) - BodyLong_avgPeriod
      BodyDojiTrailingIdx = startIdx - BodyDoji_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < (startIdx - 1))
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)),  &
            (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyDojiTrailingIdx
      do while (i < startIdx)
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyDoji_rangeType == TA_RangeType_Shadows)),  &
            (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if ((merge(1, 0, (abs((inClose((i - 1)) - inOpen((i - 1)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal /  &
            BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
            merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
            TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType ==  &
            TA_RangeType_Shadows))))) + merge(1, 0, (abs((inClose(i) - inOpen(i))) <= ((BodyDoji_factor *  &
            merge((BodyDojiPeriodTotal / BodyDoji_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyDoji_rangeType == TA_RangeType_Shadows)),  &
            (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /=  &
            0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyDoji_rangeType == TA_RangeType_Shadows)))))) == 2) then
            outInteger(outIdx) = ieor(((-merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1))))) * 100), iand(ieor(iand(((-merge(1, &
               (-1), (inClose((i - 1)) >= inOpen((i - 1))))) * 80), (-merge(1, 0, ((((inClose(i) <= inClose((i - 1))) .or.  &
               (inClose(i) <= inOpen((i - 1)))) .and. ((inOpen(i) <= inClose((i - 1))) .or. (inOpen(i) <= inOpen((i - 1)))))  &
               .and. (((inClose(i) >= inClose((i - 1))) .or. (inClose(i) >= inOpen((i - 1)))) .and. ((inOpen(i) >= inClose((i -  &
               1))) .or. (inOpen(i) >= inOpen((i - 1))))))))), ((-merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1))))) * 100)),  &
               (merge(1, 0, (((((inClose(i) < inClose((i - 1))) .or. (inClose(i) < inOpen((i - 1)))) .and. ((inOpen(i) <  &
               inClose((i - 1))) .or. (inOpen(i) < inOpen((i - 1))))) .and. ((inClose(i) > inClose((i - 1))) .or. (inClose(i) >  &
               inOpen((i - 1))))) .and. ((inOpen(i) > inClose((i - 1))) .or. (inOpen(i) > inOpen((i - 1)))))) - 1)))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody)) - merge(abs((inClose(BodyLongTrailingIdx) -  &
            inOpen(BodyLongTrailingIdx))), merge((inHigh(BodyLongTrailingIdx) - inLow(BodyLongTrailingIdx)),  &
            merge(((inHigh(BodyLongTrailingIdx) - merge(inClose(BodyLongTrailingIdx), inOpen(BodyLongTrailingIdx),  &
            (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx)))) + (merge(inOpen(BodyLongTrailingIdx),  &
            inClose(BodyLongTrailingIdx), (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx))) -  &
            inLow(BodyLongTrailingIdx))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType ==  &
            TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)))
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyDoji_rangeType == TA_RangeType_Shadows)),  &
            (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyDojiTrailingIdx) - inOpen(BodyDojiTrailingIdx))), merge((inHigh(BodyDojiTrailingIdx) -  &
            inLow(BodyDojiTrailingIdx)), merge(((inHigh(BodyDojiTrailingIdx) - merge(inClose(BodyDojiTrailingIdx),  &
            inOpen(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >= inOpen(BodyDojiTrailingIdx)))) +  &
            (merge(inOpen(BodyDojiTrailingIdx), inClose(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >=  &
            inOpen(BodyDojiTrailingIdx))) - inLow(BodyDojiTrailingIdx))), real(0, dp), (BodyDoji_rangeType ==  &
            TA_RangeType_Shadows)), (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         BodyDojiTrailingIdx = BodyDojiTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLHARAMICROSS

end module ta_func_cdlharamicross
