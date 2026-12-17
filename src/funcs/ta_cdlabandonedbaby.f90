!> Abandoned Baby (Pattern Recognition): TA-Lib's TA_CDLABANDONEDBABY,
!> translated from its C source (src/ta_func/ta_CDLABANDONEDBABY.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlabandonedbaby
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLABANDONEDBABY_Lookback, TA_CDLABANDONEDBABY

contains

integer function TA_CDLABANDONEDBABY_Lookback(optInPenetration) result(ta_ret)
   real(dp), value :: optInPenetration
   integer :: BodyDoji_avgPeriod
   integer :: BodyLong_avgPeriod
   integer :: BodyShort_avgPeriod
   ta_ret = 0
   BodyDoji_avgPeriod = TA_Globals%candleSettings(TA_BodyDoji)%avgPeriod
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyShort_avgPeriod = TA_Globals%candleSettings(TA_BodyShort)%avgPeriod
   if (optInPenetration == (-4e+37_dp)) then
      optInPenetration = 0.3_dp
   else if (.not. ((optInPenetration >= 0e0_dp) .and. (optInPenetration <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = merge(merge(BodyDoji_avgPeriod, BodyLong_avgPeriod, (BodyDoji_avgPeriod > BodyLong_avgPeriod)), BodyShort_avgPeriod,  &
      (merge(BodyDoji_avgPeriod, BodyLong_avgPeriod, (BodyDoji_avgPeriod > BodyLong_avgPeriod)) > BodyShort_avgPeriod)) + 2
   return
end function TA_CDLABANDONEDBABY_Lookback

integer function TA_CDLABANDONEDBABY(startIdx, endIdx, inOpen, inHigh, inLow, inClose, optInPenetration, outBegIdx, outNBElement,  &
   outInteger) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inOpen(0:)
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   real(dp), value :: optInPenetration
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   integer, intent(inout) :: outInteger(0:)
   real(dp) :: BodyDojiPeriodTotal
   real(dp) :: BodyLongPeriodTotal
   real(dp) :: BodyShortPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: BodyDojiTrailingIdx
   integer :: BodyLongTrailingIdx
   integer :: BodyShortTrailingIdx
   integer :: lookbackTotal
   integer :: BodyDoji_rangeType
   integer :: BodyDoji_avgPeriod
   real(dp) :: BodyDoji_factor
   integer :: BodyLong_rangeType
   integer :: BodyLong_avgPeriod
   real(dp) :: BodyLong_factor
   integer :: BodyShort_rangeType
   integer :: BodyShort_avgPeriod
   real(dp) :: BodyShort_factor
   ta_ret = 0
   BodyDoji_rangeType = TA_Globals%candleSettings(TA_BodyDoji)%rangeType
   BodyDoji_avgPeriod = TA_Globals%candleSettings(TA_BodyDoji)%avgPeriod
   BodyDoji_factor = TA_Globals%candleSettings(TA_BodyDoji)%factor
   BodyLong_rangeType = TA_Globals%candleSettings(TA_BodyLong)%rangeType
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyLong_factor = TA_Globals%candleSettings(TA_BodyLong)%factor
   BodyShort_rangeType = TA_Globals%candleSettings(TA_BodyShort)%rangeType
   BodyShort_avgPeriod = TA_Globals%candleSettings(TA_BodyShort)%avgPeriod
   BodyShort_factor = TA_Globals%candleSettings(TA_BodyShort)%factor
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInPenetration == (-4e+37_dp)) then
      optInPenetration = 0.3_dp
   else if (.not. ((optInPenetration >= 0e0_dp) .and. (optInPenetration <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_CDLABANDONEDBABY_Lookback(optInPenetration)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (((BodyDoji_rangeType == TA_RangeType_HighLow) .and. (BodyLong_rangeType == TA_RangeType_RealBody)) .and.  &
      (BodyShort_rangeType == TA_RangeType_RealBody)) then
      BodyLongPeriodTotal = 0
      BodyDojiPeriodTotal = 0
      BodyShortPeriodTotal = 0
      BodyLongTrailingIdx = (startIdx - 2) - BodyLong_avgPeriod
      BodyDojiTrailingIdx = (startIdx - 1) - BodyDoji_avgPeriod
      BodyShortTrailingIdx = startIdx - BodyShort_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < (startIdx - 2))
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyDojiTrailingIdx
      do while (i < (startIdx - 1))
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyShortTrailingIdx
      do while (i < startIdx)
         BodyShortPeriodTotal = BodyShortPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if ((((merge(1, 0, (inLow((i - 1)) > inHigh((i - 2)))) + merge(1, 0, (inHigh(i) < inLow((i - 1))))) + merge(1, 0,  &
            (inClose((i - 2)) >= inOpen((i - 2))))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 4) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, ((((abs((inClose((i - 2))  &
               - inOpen((i - 2)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i  &
               - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i -  &
               2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)))) .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) <= ((BodyDoji_factor *  &
               merge((BodyDojiPeriodTotal / BodyDoji_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) >  &
               ((BodyShort_factor * merge((BodyShortPeriodTotal / BodyShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
               TA_RangeType_RealBody)), (BodyShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows))))) .and. (inClose(i) < (inClose((i - 2)) - (abs((inClose((i - 2)) - inOpen((i - 2)))) *  &
               optInPenetration)))))))
            outIdx = outIdx + 1
         else if ((((merge(1, 0, (inHigh((i - 1)) < inLow((i - 2)))) + merge(1, 0, (inLow(i) > inHigh((i - 1))))) + merge(1, 0,  &
            (.not. (inClose((i - 2)) >= inOpen((i - 2)))))) + merge(1, 0, (inClose(i) >= inOpen(i)))) == 4) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, ((((abs((inClose((i - 2))  &
               - inOpen((i - 2)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i  &
               - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i -  &
               2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)))) .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) <= ((BodyDoji_factor *  &
               merge((BodyDojiPeriodTotal / BodyDoji_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) >  &
               ((BodyShort_factor * merge((BodyShortPeriodTotal / BodyShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
               TA_RangeType_RealBody)), (BodyShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows))))) .and. (inClose(i) > ieee_fma(abs((inClose((i - 2)) - inOpen((i - 2)))), optInPenetration, &
               inClose((i - 2))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose(BodyLongTrailingIdx) -  &
            inOpen(BodyLongTrailingIdx))), merge((inHigh(BodyLongTrailingIdx) - inLow(BodyLongTrailingIdx)),  &
            merge(((inHigh(BodyLongTrailingIdx) - merge(inClose(BodyLongTrailingIdx), inOpen(BodyLongTrailingIdx),  &
            (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx)))) + (merge(inOpen(BodyLongTrailingIdx),  &
            inClose(BodyLongTrailingIdx), (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx))) -  &
            inLow(BodyLongTrailingIdx))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
            == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)) - merge(abs((inClose(BodyDojiTrailingIdx) -  &
            inOpen(BodyDojiTrailingIdx))), merge((inHigh(BodyDojiTrailingIdx) - inLow(BodyDojiTrailingIdx)),  &
            merge(((inHigh(BodyDojiTrailingIdx) - merge(inClose(BodyDojiTrailingIdx), inOpen(BodyDojiTrailingIdx),  &
            (inClose(BodyDojiTrailingIdx) >= inOpen(BodyDojiTrailingIdx)))) + (merge(inOpen(BodyDojiTrailingIdx),  &
            inClose(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >= inOpen(BodyDojiTrailingIdx))) -  &
            inLow(BodyDojiTrailingIdx))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)))
         BodyShortPeriodTotal = BodyShortPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyShortTrailingIdx) - inOpen(BodyShortTrailingIdx))), merge((inHigh(BodyShortTrailingIdx) -  &
            inLow(BodyShortTrailingIdx)), merge(((inHigh(BodyShortTrailingIdx) - merge(inClose(BodyShortTrailingIdx),  &
            inOpen(BodyShortTrailingIdx), (inClose(BodyShortTrailingIdx) >= inOpen(BodyShortTrailingIdx)))) +  &
            (merge(inOpen(BodyShortTrailingIdx), inClose(BodyShortTrailingIdx), (inClose(BodyShortTrailingIdx) >=  &
            inOpen(BodyShortTrailingIdx))) - inLow(BodyShortTrailingIdx))), real(0, dp), (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
            TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         BodyDojiTrailingIdx = BodyDojiTrailingIdx + 1
         BodyShortTrailingIdx = BodyShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyLongPeriodTotal = 0
      BodyDojiPeriodTotal = 0
      BodyShortPeriodTotal = 0
      BodyLongTrailingIdx = (startIdx - 2) - BodyLong_avgPeriod
      BodyDojiTrailingIdx = (startIdx - 1) - BodyDoji_avgPeriod
      BodyShortTrailingIdx = startIdx - BodyShort_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < (startIdx - 2))
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)),  &
            (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyDojiTrailingIdx
      do while (i < (startIdx - 1))
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyDoji_rangeType == TA_RangeType_Shadows)),  &
            (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyShortTrailingIdx
      do while (i < startIdx)
         BodyShortPeriodTotal = BodyShortPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)),  &
            (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if ((((merge(1, 0, (inLow((i - 1)) > inHigh((i - 2)))) + merge(1, 0, (inHigh(i) < inLow((i - 1))))) + merge(1, 0,  &
            (inClose((i - 2)) >= inOpen((i - 2))))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 4) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, ((((abs((inClose((i - 2))  &
               - inOpen((i - 2)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i  &
               - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i -  &
               2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (BodyLong_rangeType ==  &
               TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType ==  &
               TA_RangeType_Shadows)))) .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) <= ((BodyDoji_factor *  &
               merge((BodyDojiPeriodTotal / BodyDoji_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (BodyDoji_rangeType == TA_RangeType_Shadows)), (BodyDoji_rangeType ==  &
               TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (BodyDoji_rangeType == TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) >  &
               ((BodyShort_factor * merge((BodyShortPeriodTotal / BodyShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyShort_rangeType ==  &
               TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType ==  &
               TA_RangeType_RealBody)), (BodyShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyShort_rangeType ==  &
               TA_RangeType_Shadows))))) .and. (inClose(i) < (inClose((i - 2)) - (abs((inClose((i - 2)) - inOpen((i - 2)))) *  &
               optInPenetration)))))))
            outIdx = outIdx + 1
         else if ((((merge(1, 0, (inHigh((i - 1)) < inLow((i - 2)))) + merge(1, 0, (inLow(i) > inHigh((i - 1))))) + merge(1, 0,  &
            (.not. (inClose((i - 2)) >= inOpen((i - 2)))))) + merge(1, 0, (inClose(i) >= inOpen(i)))) == 4) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose(i) >= inOpen(i))) * 100), (-merge(1, 0, ((((abs((inClose((i - 2))  &
               - inOpen((i - 2)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i  &
               - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i -  &
               2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (BodyLong_rangeType ==  &
               TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType ==  &
               TA_RangeType_Shadows)))) .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) <= ((BodyDoji_factor *  &
               merge((BodyDojiPeriodTotal / BodyDoji_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (BodyDoji_rangeType == TA_RangeType_Shadows)), (BodyDoji_rangeType ==  &
               TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (BodyDoji_rangeType == TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) >  &
               ((BodyShort_factor * merge((BodyShortPeriodTotal / BodyShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyShort_rangeType ==  &
               TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType ==  &
               TA_RangeType_RealBody)), (BodyShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyShort_rangeType ==  &
               TA_RangeType_Shadows))))) .and. (inClose(i) > ieee_fma(abs((inClose((i - 2)) - inOpen((i - 2)))), optInPenetration, &
               inClose((i - 2))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody)) - merge(abs((inClose(BodyLongTrailingIdx) -  &
            inOpen(BodyLongTrailingIdx))), merge((inHigh(BodyLongTrailingIdx) - inLow(BodyLongTrailingIdx)),  &
            merge(((inHigh(BodyLongTrailingIdx) - merge(inClose(BodyLongTrailingIdx), inOpen(BodyLongTrailingIdx),  &
            (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx)))) + (merge(inOpen(BodyLongTrailingIdx),  &
            inClose(BodyLongTrailingIdx), (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx))) -  &
            inLow(BodyLongTrailingIdx))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType ==  &
            TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)))
         BodyDojiPeriodTotal = BodyDojiPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (BodyDoji_rangeType == TA_RangeType_Shadows)), (BodyDoji_rangeType == TA_RangeType_HighLow)),  &
            (BodyDoji_rangeType == TA_RangeType_RealBody)) - merge(abs((inClose(BodyDojiTrailingIdx) -  &
            inOpen(BodyDojiTrailingIdx))), merge((inHigh(BodyDojiTrailingIdx) - inLow(BodyDojiTrailingIdx)),  &
            merge(((inHigh(BodyDojiTrailingIdx) - merge(inClose(BodyDojiTrailingIdx), inOpen(BodyDojiTrailingIdx),  &
            (inClose(BodyDojiTrailingIdx) >= inOpen(BodyDojiTrailingIdx)))) + (merge(inOpen(BodyDojiTrailingIdx),  &
            inClose(BodyDojiTrailingIdx), (inClose(BodyDojiTrailingIdx) >= inOpen(BodyDojiTrailingIdx))) -  &
            inLow(BodyDojiTrailingIdx))), real(0, dp), (BodyDoji_rangeType == TA_RangeType_Shadows)), (BodyDoji_rangeType ==  &
            TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody)))
         BodyShortPeriodTotal = BodyShortPeriodTotal + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)),  &
            (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType == TA_RangeType_RealBody)) -  &
            merge(abs((inClose(BodyShortTrailingIdx) - inOpen(BodyShortTrailingIdx))), merge((inHigh(BodyShortTrailingIdx) -  &
            inLow(BodyShortTrailingIdx)), merge(((inHigh(BodyShortTrailingIdx) - merge(inClose(BodyShortTrailingIdx),  &
            inOpen(BodyShortTrailingIdx), (inClose(BodyShortTrailingIdx) >= inOpen(BodyShortTrailingIdx)))) +  &
            (merge(inOpen(BodyShortTrailingIdx), inClose(BodyShortTrailingIdx), (inClose(BodyShortTrailingIdx) >=  &
            inOpen(BodyShortTrailingIdx))) - inLow(BodyShortTrailingIdx))), real(0, dp), (BodyShort_rangeType ==  &
            TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType ==  &
            TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         BodyDojiTrailingIdx = BodyDojiTrailingIdx + 1
         BodyShortTrailingIdx = BodyShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLABANDONEDBABY

end module ta_func_cdlabandonedbaby
