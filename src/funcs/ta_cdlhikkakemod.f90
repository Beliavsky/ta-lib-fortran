!> Modified Hikkake Pattern (Pattern Recognition): TA-Lib's TA_CDLHIKKAKEMOD,
!> translated from its C source (src/ta_func/ta_CDLHIKKAKEMOD.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlhikkakemod
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLHIKKAKEMOD_Lookback, TA_CDLHIKKAKEMOD

contains

integer function TA_CDLHIKKAKEMOD_Lookback() result(ta_ret)
   integer :: Near_avgPeriod
   ta_ret = 0
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   ta_ret = merge(1, Near_avgPeriod, (1 > Near_avgPeriod)) + 5
   return
end function TA_CDLHIKKAKEMOD_Lookback

integer function TA_CDLHIKKAKEMOD(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: NearPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: NearTrailingIdx
   integer :: lookbackTotal
   integer :: patternResult
   integer :: patternCount
   real(dp) :: patternHigh
   real(dp) :: patternLow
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
   lookbackTotal = TA_CDLHIKKAKEMOD_Lookback()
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
      NearPeriodTotal = 0
      NearTrailingIdx = (startIdx - 3) - Near_avgPeriod
      i = NearTrailingIdx
      do while (i < (startIdx - 3))
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i -  &
            2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      patternCount = 0
      patternResult = 0
      patternHigh = 0.0_dp
      patternLow = 0.0_dp
      i = startIdx - 3
      do while (i < startIdx)
         if (((((inHigh((i - 2)) < inHigh((i - 3))) .and. (inLow((i - 2)) > inLow((i - 3)))) .and. (inHigh((i - 1)) < inHigh((i -  &
            2)))) .and. (inLow((i - 1)) > inLow((i - 2)))) .and. ((((inHigh(i) < inHigh((i - 1))) .and. (inLow(i) < inLow((i -  &
            1)))) .and. (inClose((i - 2)) <= (inLow((i - 2)) + ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
            TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)))))) .or. (((inHigh(i) > inHigh((i - 1))) .and. (inLow(i) > inLow((i - 1)))) .and. (inClose((i  &
            - 2)) >= (inHigh((i - 2)) - ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i - 2)) -  &
            inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)),  &
            inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i -  &
            2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (Near_avgPeriod  &
            /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows)))))))) then
            patternResult = 100 * merge(1, (-1), (inHigh(i) < inHigh((i - 1))))
            patternHigh = inHigh((i - 1))
            patternLow = inLow((i - 1))
            patternCount = 4
         else if ((patternCount > 0) .and. (((patternResult > 0) .and. (inClose(i) > patternHigh)) .or. ((patternResult < 0)  &
            .and. (inClose(i) < patternLow)))) then
            patternCount = 0
         end if
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose((NearTrailingIdx - 2)) -  &
            inOpen((NearTrailingIdx - 2)))), merge((inHigh((NearTrailingIdx - 2)) - inLow((NearTrailingIdx - 2))),  &
            merge(((inHigh((NearTrailingIdx - 2)) - merge(inClose((NearTrailingIdx - 2)), inOpen((NearTrailingIdx - 2)),  &
            (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2))))) + (merge(inOpen((NearTrailingIdx - 2)),  &
            inClose((NearTrailingIdx - 2)), (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2)))) -  &
            inLow((NearTrailingIdx - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
            == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         NearTrailingIdx = NearTrailingIdx + 1
         if (patternCount > 0) then
            patternCount = patternCount - 1
         end if
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((((inHigh((i - 2)) < inHigh((i - 3))) .and. (inLow((i - 2)) > inLow((i - 3)))) .and. (inHigh((i - 1)) < inHigh((i -  &
            2)))) .and. (inLow((i - 1)) > inLow((i - 2)))) .and. ((((inHigh(i) < inHigh((i - 1))) .and. (inLow(i) < inLow((i -  &
            1)))) .and. (inClose((i - 2)) <= (inLow((i - 2)) + ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
            TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)))))) .or. (((inHigh(i) > inHigh((i - 1))) .and. (inLow(i) > inLow((i - 1)))) .and. (inClose((i  &
            - 2)) >= (inHigh((i - 2)) - ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i - 2)) -  &
            inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)),  &
            inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i -  &
            2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (Near_avgPeriod  &
            /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows)))))))) then
            patternResult = 100 * merge(1, (-1), (inHigh(i) < inHigh((i - 1))))
            patternHigh = inHigh((i - 1))
            patternLow = inLow((i - 1))
            patternCount = 4
            outInteger(outIdx) = patternResult
            outIdx = outIdx + 1
         else if ((patternCount > 0) .and. (((patternResult > 0) .and. (inClose(i) > patternHigh)) .or. ((patternResult < 0)  &
            .and. (inClose(i) < patternLow)))) then
            outInteger(outIdx) = patternResult + (100 * merge(1, (-1), (patternResult > 0)))
            outIdx = outIdx + 1
            patternCount = 0
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose((NearTrailingIdx - 2)) -  &
            inOpen((NearTrailingIdx - 2)))), merge((inHigh((NearTrailingIdx - 2)) - inLow((NearTrailingIdx - 2))),  &
            merge(((inHigh((NearTrailingIdx - 2)) - merge(inClose((NearTrailingIdx - 2)), inOpen((NearTrailingIdx - 2)),  &
            (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2))))) + (merge(inOpen((NearTrailingIdx - 2)),  &
            inClose((NearTrailingIdx - 2)), (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2)))) -  &
            inLow((NearTrailingIdx - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
            == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         NearTrailingIdx = NearTrailingIdx + 1
         if (patternCount > 0) then
            patternCount = patternCount - 1
         end if
         i = i + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (Near_rangeType == TA_RangeType_HighLow) then
      NearPeriodTotal = 0
      NearTrailingIdx = (startIdx - 3) - Near_avgPeriod
      i = NearTrailingIdx
      do while (i < (startIdx - 3))
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i -  &
            2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      patternCount = 0
      patternResult = 0
      patternHigh = 0.0_dp
      patternLow = 0.0_dp
      i = startIdx - 3
      do while (i < startIdx)
         if (((((inHigh((i - 2)) < inHigh((i - 3))) .and. (inLow((i - 2)) > inLow((i - 3)))) .and. (inHigh((i - 1)) < inHigh((i -  &
            2)))) .and. (inLow((i - 1)) > inLow((i - 2)))) .and. ((((inHigh(i) < inHigh((i - 1))) .and. (inLow(i) < inLow((i -  &
            1)))) .and. (inClose((i - 2)) <= (inLow((i - 2)) + ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
            TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows)))))) .or. (((inHigh(i) > inHigh((i - 1))) .and. (inLow(i) > inLow((i - 1)))) .and. (inClose((i  &
            - 2)) >= (inHigh((i - 2)) - ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i - 2)) -  &
            inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)),  &
            inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i -  &
            2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod /=  &
            0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))))) then
            patternResult = 100 * merge(1, (-1), (inHigh(i) < inHigh((i - 1))))
            patternHigh = inHigh((i - 1))
            patternLow = inLow((i - 1))
            patternCount = 4
         else if ((patternCount > 0) .and. (((patternResult > 0) .and. (inClose(i) > patternHigh)) .or. ((patternResult < 0)  &
            .and. (inClose(i) < patternLow)))) then
            patternCount = 0
         end if
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)) - merge(abs((inClose((NearTrailingIdx - 2)) -  &
            inOpen((NearTrailingIdx - 2)))), merge((inHigh((NearTrailingIdx - 2)) - inLow((NearTrailingIdx - 2))),  &
            merge(((inHigh((NearTrailingIdx - 2)) - merge(inClose((NearTrailingIdx - 2)), inOpen((NearTrailingIdx - 2)),  &
            (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2))))) + (merge(inOpen((NearTrailingIdx - 2)),  &
            inClose((NearTrailingIdx - 2)), (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2)))) -  &
            inLow((NearTrailingIdx - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow  &
            == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)))
         NearTrailingIdx = NearTrailingIdx + 1
         if (patternCount > 0) then
            patternCount = patternCount - 1
         end if
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((((inHigh((i - 2)) < inHigh((i - 3))) .and. (inLow((i - 2)) > inLow((i - 3)))) .and. (inHigh((i - 1)) < inHigh((i -  &
            2)))) .and. (inLow((i - 1)) > inLow((i - 2)))) .and. ((((inHigh(i) < inHigh((i - 1))) .and. (inLow(i) < inLow((i -  &
            1)))) .and. (inClose((i - 2)) <= (inLow((i - 2)) + ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
            TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows)))))) .or. (((inHigh(i) > inHigh((i - 1))) .and. (inLow(i) > inLow((i - 1)))) .and. (inClose((i  &
            - 2)) >= (inHigh((i - 2)) - ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i - 2)) -  &
            inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)),  &
            inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i -  &
            2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod /=  &
            0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))))) then
            patternResult = 100 * merge(1, (-1), (inHigh(i) < inHigh((i - 1))))
            patternHigh = inHigh((i - 1))
            patternLow = inLow((i - 1))
            patternCount = 4
            outInteger(outIdx) = patternResult
            outIdx = outIdx + 1
         else if ((patternCount > 0) .and. (((patternResult > 0) .and. (inClose(i) > patternHigh)) .or. ((patternResult < 0)  &
            .and. (inClose(i) < patternLow)))) then
            outInteger(outIdx) = patternResult + (100 * merge(1, (-1), (patternResult > 0)))
            outIdx = outIdx + 1
            patternCount = 0
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)) - merge(abs((inClose((NearTrailingIdx - 2)) -  &
            inOpen((NearTrailingIdx - 2)))), merge((inHigh((NearTrailingIdx - 2)) - inLow((NearTrailingIdx - 2))),  &
            merge(((inHigh((NearTrailingIdx - 2)) - merge(inClose((NearTrailingIdx - 2)), inOpen((NearTrailingIdx - 2)),  &
            (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2))))) + (merge(inOpen((NearTrailingIdx - 2)),  &
            inClose((NearTrailingIdx - 2)), (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2)))) -  &
            inLow((NearTrailingIdx - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow  &
            == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)))
         NearTrailingIdx = NearTrailingIdx + 1
         if (patternCount > 0) then
            patternCount = patternCount - 1
         end if
         i = i + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (Near_rangeType == TA_RangeType_Shadows) then
      NearPeriodTotal = 0
      NearTrailingIdx = (startIdx - 3) - Near_avgPeriod
      i = NearTrailingIdx
      do while (i < (startIdx - 3))
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i -  &
            2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody))
         i = i + 1
      end do
      patternCount = 0
      patternResult = 0
      patternHigh = 0.0_dp
      patternLow = 0.0_dp
      i = startIdx - 3
      do while (i < startIdx)
         if (((((inHigh((i - 2)) < inHigh((i - 3))) .and. (inLow((i - 2)) > inLow((i - 3)))) .and. (inHigh((i - 1)) < inHigh((i -  &
            2)))) .and. (inLow((i - 1)) > inLow((i - 2)))) .and. ((((inHigh(i) < inHigh((i - 1))) .and. (inLow(i) < inLow((i -  &
            1)))) .and. (inClose((i - 2)) <= (inLow((i - 2)) + ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_Shadows ==  &
            TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows ==  &
            TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows ==  &
            TA_RangeType_Shadows)))))) .or. (((inHigh(i) > inHigh((i - 1))) .and. (inLow(i) > inLow((i - 1)))) .and. (inClose((i  &
            - 2)) >= (inHigh((i - 2)) - ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i - 2)) -  &
            inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)),  &
            inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i -  &
            2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
            (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (Near_avgPeriod /=  &
            0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows)))))))) then
            patternResult = 100 * merge(1, (-1), (inHigh(i) < inHigh((i - 1))))
            patternHigh = inHigh((i - 1))
            patternLow = inLow((i - 1))
            patternCount = 4
         else if ((patternCount > 0) .and. (((patternResult > 0) .and. (inClose(i) > patternHigh)) .or. ((patternResult < 0)  &
            .and. (inClose(i) < patternLow)))) then
            patternCount = 0
         end if
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody)) - merge(abs((inClose((NearTrailingIdx - 2)) -  &
            inOpen((NearTrailingIdx - 2)))), merge((inHigh((NearTrailingIdx - 2)) - inLow((NearTrailingIdx - 2))),  &
            merge(((inHigh((NearTrailingIdx - 2)) - merge(inClose((NearTrailingIdx - 2)), inOpen((NearTrailingIdx - 2)),  &
            (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2))))) + (merge(inOpen((NearTrailingIdx - 2)),  &
            inClose((NearTrailingIdx - 2)), (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2)))) -  &
            inLow((NearTrailingIdx - 2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows  &
            == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)))
         NearTrailingIdx = NearTrailingIdx + 1
         if (patternCount > 0) then
            patternCount = patternCount - 1
         end if
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((((inHigh((i - 2)) < inHigh((i - 3))) .and. (inLow((i - 2)) > inLow((i - 3)))) .and. (inHigh((i - 1)) < inHigh((i -  &
            2)))) .and. (inLow((i - 1)) > inLow((i - 2)))) .and. ((((inHigh(i) < inHigh((i - 1))) .and. (inLow(i) < inLow((i -  &
            1)))) .and. (inClose((i - 2)) <= (inLow((i - 2)) + ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_Shadows ==  &
            TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows ==  &
            TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows ==  &
            TA_RangeType_Shadows)))))) .or. (((inHigh(i) > inHigh((i - 1))) .and. (inLow(i) > inLow((i - 1)))) .and. (inClose((i  &
            - 2)) >= (inHigh((i - 2)) - ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i - 2)) -  &
            inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)),  &
            inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i -  &
            2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
            (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (Near_avgPeriod /=  &
            0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows)))))))) then
            patternResult = 100 * merge(1, (-1), (inHigh(i) < inHigh((i - 1))))
            patternHigh = inHigh((i - 1))
            patternLow = inLow((i - 1))
            patternCount = 4
            outInteger(outIdx) = patternResult
            outIdx = outIdx + 1
         else if ((patternCount > 0) .and. (((patternResult > 0) .and. (inClose(i) > patternHigh)) .or. ((patternResult < 0)  &
            .and. (inClose(i) < patternLow)))) then
            outInteger(outIdx) = patternResult + (100 * merge(1, (-1), (patternResult > 0)))
            outIdx = outIdx + 1
            patternCount = 0
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody)) - merge(abs((inClose((NearTrailingIdx - 2)) -  &
            inOpen((NearTrailingIdx - 2)))), merge((inHigh((NearTrailingIdx - 2)) - inLow((NearTrailingIdx - 2))),  &
            merge(((inHigh((NearTrailingIdx - 2)) - merge(inClose((NearTrailingIdx - 2)), inOpen((NearTrailingIdx - 2)),  &
            (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2))))) + (merge(inOpen((NearTrailingIdx - 2)),  &
            inClose((NearTrailingIdx - 2)), (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2)))) -  &
            inLow((NearTrailingIdx - 2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows  &
            == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)))
         NearTrailingIdx = NearTrailingIdx + 1
         if (patternCount > 0) then
            patternCount = patternCount - 1
         end if
         i = i + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      NearPeriodTotal = 0
      NearTrailingIdx = (startIdx - 3) - Near_avgPeriod
      i = NearTrailingIdx
      do while (i < (startIdx - 3))
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i -  &
            2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody))
         i = i + 1
      end do
      patternCount = 0
      patternResult = 0
      patternHigh = 0.0_dp
      patternLow = 0.0_dp
      i = startIdx - 3
      do while (i < startIdx)
         if (((((inHigh((i - 2)) < inHigh((i - 3))) .and. (inLow((i - 2)) > inLow((i - 3)))) .and. (inHigh((i - 1)) < inHigh((i -  &
            2)))) .and. (inLow((i - 1)) > inLow((i - 2)))) .and. ((((inHigh(i) < inHigh((i - 1))) .and. (inLow(i) < inLow((i -  &
            1)))) .and. (inClose((i - 2)) <= (inLow((i - 2)) + ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (Near_rangeType ==  &
            TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)),  &
            (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType == TA_RangeType_Shadows)))))) .or. (((inHigh(i)  &
            > inHigh((i - 1))) .and. (inLow(i) > inLow((i - 1)))) .and. (inClose((i - 2)) >= (inHigh((i - 2)) - ((Near_factor *  &
            merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType ==  &
            TA_RangeType_Shadows)))))))) then
            patternResult = 100 * merge(1, (-1), (inHigh(i) < inHigh((i - 1))))
            patternHigh = inHigh((i - 1))
            patternLow = inLow((i - 1))
            patternCount = 4
         else if ((patternCount > 0) .and. (((patternResult > 0) .and. (inClose(i) > patternHigh)) .or. ((patternResult < 0)  &
            .and. (inClose(i) < patternLow)))) then
            patternCount = 0
         end if
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody)) - merge(abs((inClose((NearTrailingIdx - 2)) - inOpen((NearTrailingIdx - 2)))),  &
            merge((inHigh((NearTrailingIdx - 2)) - inLow((NearTrailingIdx - 2))), merge(((inHigh((NearTrailingIdx - 2)) -  &
            merge(inClose((NearTrailingIdx - 2)), inOpen((NearTrailingIdx - 2)), (inClose((NearTrailingIdx - 2)) >=  &
            inOpen((NearTrailingIdx - 2))))) + (merge(inOpen((NearTrailingIdx - 2)), inClose((NearTrailingIdx - 2)),  &
            (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2)))) - inLow((NearTrailingIdx - 2)))), real(0, dp),  &
            (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody)))
         NearTrailingIdx = NearTrailingIdx + 1
         if (patternCount > 0) then
            patternCount = patternCount - 1
         end if
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((((inHigh((i - 2)) < inHigh((i - 3))) .and. (inLow((i - 2)) > inLow((i - 3)))) .and. (inHigh((i - 1)) < inHigh((i -  &
            2)))) .and. (inLow((i - 1)) > inLow((i - 2)))) .and. ((((inHigh(i) < inHigh((i - 1))) .and. (inLow(i) < inLow((i -  &
            1)))) .and. (inClose((i - 2)) <= (inLow((i - 2)) + ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (Near_rangeType ==  &
            TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)),  &
            (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType == TA_RangeType_Shadows)))))) .or. (((inHigh(i)  &
            > inHigh((i - 1))) .and. (inLow(i) > inLow((i - 1)))) .and. (inClose((i - 2)) >= (inHigh((i - 2)) - ((Near_factor *  &
            merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType ==  &
            TA_RangeType_Shadows)))))))) then
            patternResult = 100 * merge(1, (-1), (inHigh(i) < inHigh((i - 1))))
            patternHigh = inHigh((i - 1))
            patternLow = inLow((i - 1))
            patternCount = 4
            outInteger(outIdx) = patternResult
            outIdx = outIdx + 1
         else if ((patternCount > 0) .and. (((patternResult > 0) .and. (inClose(i) > patternHigh)) .or. ((patternResult < 0)  &
            .and. (inClose(i) < patternLow)))) then
            outInteger(outIdx) = patternResult + (100 * merge(1, (-1), (patternResult > 0)))
            outIdx = outIdx + 1
            patternCount = 0
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody)) - merge(abs((inClose((NearTrailingIdx - 2)) - inOpen((NearTrailingIdx - 2)))),  &
            merge((inHigh((NearTrailingIdx - 2)) - inLow((NearTrailingIdx - 2))), merge(((inHigh((NearTrailingIdx - 2)) -  &
            merge(inClose((NearTrailingIdx - 2)), inOpen((NearTrailingIdx - 2)), (inClose((NearTrailingIdx - 2)) >=  &
            inOpen((NearTrailingIdx - 2))))) + (merge(inOpen((NearTrailingIdx - 2)), inClose((NearTrailingIdx - 2)),  &
            (inClose((NearTrailingIdx - 2)) >= inOpen((NearTrailingIdx - 2)))) - inLow((NearTrailingIdx - 2)))), real(0, dp),  &
            (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody)))
         NearTrailingIdx = NearTrailingIdx + 1
         if (patternCount > 0) then
            patternCount = patternCount - 1
         end if
         i = i + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLHIKKAKEMOD

end module ta_func_cdlhikkakemod
