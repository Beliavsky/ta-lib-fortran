!> Up/Down-gap side-by-side white lines (Pattern Recognition): TA-Lib's TA_CDLGAPSIDESIDEWHITE,
!> translated from its C source (src/ta_func/ta_CDLGAPSIDESIDEWHITE.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlgapsidesidewhite
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLGAPSIDESIDEWHITE_Lookback, TA_CDLGAPSIDESIDEWHITE

contains

integer function TA_CDLGAPSIDESIDEWHITE_Lookback() result(ta_ret)
   integer :: Equal_avgPeriod
   integer :: Near_avgPeriod
   ta_ret = 0
   Equal_avgPeriod = TA_Globals%candleSettings(TA_Equal)%avgPeriod
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   ta_ret = merge(Near_avgPeriod, Equal_avgPeriod, (Near_avgPeriod > Equal_avgPeriod)) + 2
   return
end function TA_CDLGAPSIDESIDEWHITE_Lookback

integer function TA_CDLGAPSIDESIDEWHITE(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: EqualPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: NearTrailingIdx
   integer :: EqualTrailingIdx
   integer :: lookbackTotal
   integer :: Equal_rangeType
   integer :: Equal_avgPeriod
   real(dp) :: Equal_factor
   integer :: Near_rangeType
   integer :: Near_avgPeriod
   real(dp) :: Near_factor
   ta_ret = 0
   Equal_rangeType = TA_Globals%candleSettings(TA_Equal)%rangeType
   Equal_avgPeriod = TA_Globals%candleSettings(TA_Equal)%avgPeriod
   Equal_factor = TA_Globals%candleSettings(TA_Equal)%factor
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
   lookbackTotal = TA_CDLGAPSIDESIDEWHITE_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if ((Equal_rangeType == TA_RangeType_HighLow) .and. (Near_rangeType == TA_RangeType_HighLow)) then
      NearPeriodTotal = 0
      EqualPeriodTotal = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      EqualTrailingIdx = startIdx - Equal_avgPeriod
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
            1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = EqualTrailingIdx
      do while (i < startIdx)
         EqualPeriodTotal = EqualPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i  &
            - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if ((merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) + merge(1, 0, (inClose(i) >= inOpen(i)))) == 2) then
            outInteger(outIdx) = iand(merge(100, (-100), (merge(1, 0, (merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1))  &
               < inClose((i - 1)))) > merge(inOpen((i - 2)), inClose((i - 2)), (inOpen((i - 2)) > inClose((i - 2)))))) /= 0)),  &
               (-merge(1, 0, (((((((((((((inOpen((i - 1)) > inOpen((i - 2))) .and. (inOpen((i - 1)) > inClose((i - 2)))) .and.  &
               (inClose((i - 1)) > inOpen((i - 2)))) .and. (inClose((i - 1)) > inClose((i - 2)))) .and. (inOpen(i) > inOpen((i -  &
               2)))) .and. (inOpen(i) > inClose((i - 2)))) .and. (inClose(i) > inOpen((i - 2)))) .and. (inClose(i) > inClose((i -  &
               2)))) .or. ((((((((inOpen((i - 1)) < inOpen((i - 2))) .and. (inOpen((i - 1)) < inClose((i - 2)))) .and.  &
               (inClose((i - 1)) < inOpen((i - 2)))) .and. (inClose((i - 1)) < inClose((i - 2)))) .and. (inOpen(i) < inOpen((i -  &
               2)))) .and. (inOpen(i) < inClose((i - 2)))) .and. (inClose(i) < inOpen((i - 2)))) .and. (inClose(i) < inClose((i -  &
               2))))) .and. (abs((inClose(i) - inOpen(i))) >= (abs((inClose((i - 1)) - inOpen((i - 1)))) - ((Near_factor *  &
               merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1))  &
               - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
               inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
               1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. (abs((inClose(i) - inOpen(i))) <=  &
               (abs((inClose((i - 1)) - inOpen((i - 1)))) + ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod),  &
               merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1))  &
               - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)),  &
               inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
               TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)))))) .and. (inOpen(i) >= (inOpen((i - 1)) - ((Equal_factor * merge((EqualPeriodTotal /  &
               Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
               merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
               (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. (inOpen(i) <= (inOpen((i - 1)) + ((Equal_factor *  &
               merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
               1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
               inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
               1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i  &
            - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)) - merge(abs((inClose((NearTrailingIdx - 1)) -  &
            inOpen((NearTrailingIdx - 1)))), merge((inHigh((NearTrailingIdx - 1)) - inLow((NearTrailingIdx - 1))),  &
            merge(((inHigh((NearTrailingIdx - 1)) - merge(inClose((NearTrailingIdx - 1)), inOpen((NearTrailingIdx - 1)),  &
            (inClose((NearTrailingIdx - 1)) >= inOpen((NearTrailingIdx - 1))))) + (merge(inOpen((NearTrailingIdx - 1)),  &
            inClose((NearTrailingIdx - 1)), (inClose((NearTrailingIdx - 1)) >= inOpen((NearTrailingIdx - 1)))) -  &
            inLow((NearTrailingIdx - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow  &
            == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)))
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
         i = i + 1
         NearTrailingIdx = NearTrailingIdx + 1
         EqualTrailingIdx = EqualTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      NearPeriodTotal = 0
      EqualPeriodTotal = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      EqualTrailingIdx = startIdx - Equal_avgPeriod
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
            1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody))
         i = i + 1
      end do
      i = EqualTrailingIdx
      do while (i < startIdx)
         EqualPeriodTotal = EqualPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i  &
            - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if ((merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) + merge(1, 0, (inClose(i) >= inOpen(i)))) == 2) then
            outInteger(outIdx) = iand(merge(100, (-100), (merge(1, 0, (merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1))  &
               < inClose((i - 1)))) > merge(inOpen((i - 2)), inClose((i - 2)), (inOpen((i - 2)) > inClose((i - 2)))))) /= 0)),  &
               (-merge(1, 0, (((((((((((((inOpen((i - 1)) > inOpen((i - 2))) .and. (inOpen((i - 1)) > inClose((i - 2)))) .and.  &
               (inClose((i - 1)) > inOpen((i - 2)))) .and. (inClose((i - 1)) > inClose((i - 2)))) .and. (inOpen(i) > inOpen((i -  &
               2)))) .and. (inOpen(i) > inClose((i - 2)))) .and. (inClose(i) > inOpen((i - 2)))) .and. (inClose(i) > inClose((i -  &
               2)))) .or. ((((((((inOpen((i - 1)) < inOpen((i - 2))) .and. (inOpen((i - 1)) < inClose((i - 2)))) .and.  &
               (inClose((i - 1)) < inOpen((i - 2)))) .and. (inClose((i - 1)) < inClose((i - 2)))) .and. (inOpen(i) < inOpen((i -  &
               2)))) .and. (inOpen(i) < inClose((i - 2)))) .and. (inClose(i) < inOpen((i - 2)))) .and. (inClose(i) < inClose((i -  &
               2))))) .and. (abs((inClose(i) - inOpen(i))) >= (abs((inClose((i - 1)) - inOpen((i - 1)))) - ((Near_factor *  &
               merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1))  &
               - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
               inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
               1)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)),  &
               (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType  &
               == TA_RangeType_Shadows)))))) .and. (abs((inClose(i) - inOpen(i))) <= (abs((inClose((i - 1)) - inOpen((i - 1)))) +  &
               ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType ==  &
               TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (Near_rangeType == TA_RangeType_Shadows)))))) .and. (inOpen(i) >= (inOpen((i - 1)) - ((Equal_factor *  &
               merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
               1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
               inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
               1)))), real(0, dp), (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)),  &
               (Equal_rangeType == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (Equal_rangeType == TA_RangeType_Shadows)))))) .and. (inOpen(i) <= (inOpen((i - 1)) + ((Equal_factor *  &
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
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i  &
            - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody)) - merge(abs((inClose((NearTrailingIdx - 1)) - inOpen((NearTrailingIdx - 1)))),  &
            merge((inHigh((NearTrailingIdx - 1)) - inLow((NearTrailingIdx - 1))), merge(((inHigh((NearTrailingIdx - 1)) -  &
            merge(inClose((NearTrailingIdx - 1)), inOpen((NearTrailingIdx - 1)), (inClose((NearTrailingIdx - 1)) >=  &
            inOpen((NearTrailingIdx - 1))))) + (merge(inOpen((NearTrailingIdx - 1)), inClose((NearTrailingIdx - 1)),  &
            (inClose((NearTrailingIdx - 1)) >= inOpen((NearTrailingIdx - 1)))) - inLow((NearTrailingIdx - 1)))), real(0, dp),  &
            (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody)))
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
         i = i + 1
         NearTrailingIdx = NearTrailingIdx + 1
         EqualTrailingIdx = EqualTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLGAPSIDESIDEWHITE

end module ta_func_cdlgapsidesidewhite
