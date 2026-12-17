!> Rickshaw Man (Pattern Recognition): TA-Lib's TA_CDLRICKSHAWMAN,
!> translated from its C source (src/ta_func/ta_CDLRICKSHAWMAN.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlrickshawman
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLRICKSHAWMAN_Lookback, TA_CDLRICKSHAWMAN

contains

integer function TA_CDLRICKSHAWMAN_Lookback() result(ta_ret)
   integer :: BodyDoji_avgPeriod
   integer :: Near_avgPeriod
   integer :: ShadowLong_avgPeriod
   ta_ret = 0
   BodyDoji_avgPeriod = TA_Globals%candleSettings(TA_BodyDoji)%avgPeriod
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   ShadowLong_avgPeriod = TA_Globals%candleSettings(TA_ShadowLong)%avgPeriod
   ta_ret = merge(merge(BodyDoji_avgPeriod, ShadowLong_avgPeriod, (BodyDoji_avgPeriod > ShadowLong_avgPeriod)), Near_avgPeriod,  &
      (merge(BodyDoji_avgPeriod, ShadowLong_avgPeriod, (BodyDoji_avgPeriod > ShadowLong_avgPeriod)) > Near_avgPeriod))
   return
end function TA_CDLRICKSHAWMAN_Lookback

integer function TA_CDLRICKSHAWMAN(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: ShadowLongPeriodTotal
   real(dp) :: NearPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: BodyDojiTrailingIdx
   integer :: ShadowLongTrailingIdx
   integer :: NearTrailingIdx
   integer :: lookbackTotal
   integer :: BodyDoji_rangeType
   integer :: BodyDoji_avgPeriod
   real(dp) :: BodyDoji_factor
   integer :: Near_rangeType
   integer :: Near_avgPeriod
   real(dp) :: Near_factor
   integer :: ShadowLong_rangeType
   integer :: ShadowLong_avgPeriod
   real(dp) :: ShadowLong_factor
   ta_ret = 0
   BodyDoji_rangeType = TA_Globals%candleSettings(TA_BodyDoji)%rangeType
   BodyDoji_avgPeriod = TA_Globals%candleSettings(TA_BodyDoji)%avgPeriod
   BodyDoji_factor = TA_Globals%candleSettings(TA_BodyDoji)%factor
   Near_rangeType = TA_Globals%candleSettings(TA_Near)%rangeType
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   Near_factor = TA_Globals%candleSettings(TA_Near)%factor
   ShadowLong_rangeType = TA_Globals%candleSettings(TA_ShadowLong)%rangeType
   ShadowLong_avgPeriod = TA_Globals%candleSettings(TA_ShadowLong)%avgPeriod
   ShadowLong_factor = TA_Globals%candleSettings(TA_ShadowLong)%factor
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   lookbackTotal = TA_CDLRICKSHAWMAN_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (((BodyDoji_rangeType == TA_RangeType_HighLow) .and. (Near_rangeType == TA_RangeType_HighLow)) .and. (ShadowLong_rangeType  &
      == TA_RangeType_RealBody)) then
      BodyDojiPeriodTotal = 0
      BodyDojiTrailingIdx = startIdx - BodyDoji_avgPeriod
      ShadowLongPeriodTotal = 0
      ShadowLongTrailingIdx = startIdx - ShadowLong_avgPeriod
      NearPeriodTotal = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      i = BodyDojiTrailingIdx
      do while (i < startIdx)
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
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
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      outIdx = 0
      do
         if (abs((inClose(i) - inOpen(i))) <= ((BodyDoji_factor * merge((BodyDojiPeriodTotal / BodyDoji_avgPeriod),  &
            merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i),  &
            (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)))) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((((merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))  &
               > ((ShadowLong_factor * merge((ShadowLongPeriodTotal / ShadowLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
               TA_RangeType_RealBody)), (ShadowLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)))) .and. ((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) >  &
               ((ShadowLong_factor * merge((ShadowLongPeriodTotal / ShadowLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
               TA_RangeType_RealBody)), (ShadowLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows))))) .and. ((inOpen(i) <= ((inLow(i) + ((inHigh(i) - inLow(i)) / 2)) + ((Near_factor *  &
               merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
               merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
               (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
               (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod  &
               /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .or. (inClose(i) <=  &
               ((inLow(i) + ((inHigh(i) - inLow(i)) / 2)) + ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod),  &
               merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), &
               (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows))))))) .and. ((inOpen(i) >= ((inLow(i) + ((inHigh(i) - inLow(i)) /  &
               2)) - ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
               TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows))))) .or. (inClose(i) >= ((inLow(i) + ((inHigh(i) - inLow(i)) / 2)) - ((Near_factor *  &
               merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
               merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
               (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
               (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod  &
               /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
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
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(NearTrailingIdx) - inOpen(NearTrailingIdx))), merge((inHigh(NearTrailingIdx) -  &
            inLow(NearTrailingIdx)), merge(((inHigh(NearTrailingIdx) - merge(inClose(NearTrailingIdx), inOpen(NearTrailingIdx),  &
            (inClose(NearTrailingIdx) >= inOpen(NearTrailingIdx)))) + (merge(inOpen(NearTrailingIdx), inClose(NearTrailingIdx),  &
            (inClose(NearTrailingIdx) >= inOpen(NearTrailingIdx))) - inLow(NearTrailingIdx))), real(0, dp), (TA_RangeType_HighLow  &
            == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
            TA_RangeType_RealBody)))
         i = i + 1
         BodyDojiTrailingIdx = BodyDojiTrailingIdx + 1
         ShadowLongTrailingIdx = ShadowLongTrailingIdx + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyDojiPeriodTotal = 0
      BodyDojiTrailingIdx = startIdx - BodyDoji_avgPeriod
      ShadowLongPeriodTotal = 0
      ShadowLongTrailingIdx = startIdx - ShadowLong_avgPeriod
      NearPeriodTotal = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      i = BodyDojiTrailingIdx
      do while (i < startIdx)
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyDoji_rangeType == TA_RangeType_Shadows)),  &
            (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody))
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
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)),  &
            (Near_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      outIdx = 0
      do
         if (abs((inClose(i) - inOpen(i))) <= ((BodyDoji_factor * merge((BodyDojiPeriodTotal / BodyDoji_avgPeriod),  &
            merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i),  &
            (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
            (BodyDoji_rangeType == TA_RangeType_Shadows)), (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType ==  &
            TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyDoji_rangeType ==  &
            TA_RangeType_Shadows)))) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((((merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))  &
               > ((ShadowLong_factor * merge((ShadowLongPeriodTotal / ShadowLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowLong_rangeType ==  &
               TA_RangeType_Shadows)), (ShadowLong_rangeType == TA_RangeType_HighLow)), (ShadowLong_rangeType ==  &
               TA_RangeType_RealBody)), (ShadowLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowLong_rangeType ==  &
               TA_RangeType_Shadows)))) .and. ((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) >  &
               ((ShadowLong_factor * merge((ShadowLongPeriodTotal / ShadowLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowLong_rangeType ==  &
               TA_RangeType_Shadows)), (ShadowLong_rangeType == TA_RangeType_HighLow)), (ShadowLong_rangeType ==  &
               TA_RangeType_RealBody)), (ShadowLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowLong_rangeType ==  &
               TA_RangeType_Shadows))))) .and. ((inOpen(i) <= ((inLow(i) + ((inHigh(i) - inLow(i)) / 2)) + ((Near_factor *  &
               merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
               merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
               (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType  &
               == TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, &
               1.0_dp, (Near_rangeType == TA_RangeType_Shadows))))) .or. (inClose(i) <= ((inLow(i) + ((inHigh(i) - inLow(i)) /  &
               2)) + ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (Near_rangeType ==  &
               TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)),  &
               (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType == TA_RangeType_Shadows))))))) .and.  &
               ((inOpen(i) >= ((inLow(i) + ((inHigh(i) - inLow(i)) / 2)) - ((Near_factor * merge((NearPeriodTotal /  &
               Near_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
               merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType ==  &
               TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (Near_rangeType == TA_RangeType_Shadows))))) .or. (inClose(i) >= ((inLow(i) + ((inHigh(i) - inLow(i)) /  &
               2)) - ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (Near_rangeType ==  &
               TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)),  &
               (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType == TA_RangeType_Shadows))))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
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
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType ==  &
            TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)) - merge(abs((inClose(NearTrailingIdx) -  &
            inOpen(NearTrailingIdx))), merge((inHigh(NearTrailingIdx) - inLow(NearTrailingIdx)), merge(((inHigh(NearTrailingIdx)  &
            - merge(inClose(NearTrailingIdx), inOpen(NearTrailingIdx), (inClose(NearTrailingIdx) >= inOpen(NearTrailingIdx)))) +  &
            (merge(inOpen(NearTrailingIdx), inClose(NearTrailingIdx), (inClose(NearTrailingIdx) >= inOpen(NearTrailingIdx))) -  &
            inLow(NearTrailingIdx))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType ==  &
            TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)))
         i = i + 1
         BodyDojiTrailingIdx = BodyDojiTrailingIdx + 1
         ShadowLongTrailingIdx = ShadowLongTrailingIdx + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLRICKSHAWMAN

end module ta_func_cdlrickshawman
