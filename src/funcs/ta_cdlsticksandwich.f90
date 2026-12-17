!> Stick Sandwich (Pattern Recognition): TA-Lib's TA_CDLSTICKSANDWICH,
!> translated from its C source (src/ta_func/ta_CDLSTICKSANDWICH.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlsticksandwich
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLSTICKSANDWICH_Lookback, TA_CDLSTICKSANDWICH

contains

integer function TA_CDLSTICKSANDWICH_Lookback() result(ta_ret)
   integer :: Equal_avgPeriod
   ta_ret = 0
   Equal_avgPeriod = TA_Globals%candleSettings(TA_Equal)%avgPeriod
   ta_ret = Equal_avgPeriod + 2
   return
end function TA_CDLSTICKSANDWICH_Lookback

integer function TA_CDLSTICKSANDWICH(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   integer :: i
   integer :: outIdx
   integer :: EqualTrailingIdx
   integer :: lookbackTotal
   integer :: Equal_rangeType
   integer :: Equal_avgPeriod
   real(dp) :: Equal_factor
   ta_ret = 0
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
   lookbackTotal = TA_CDLSTICKSANDWICH_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (Equal_rangeType == TA_RangeType_RealBody) then
      EqualPeriodTotal = 0
      EqualTrailingIdx = startIdx - Equal_avgPeriod
      i = EqualTrailingIdx
      do while (i < startIdx)
         EqualPeriodTotal = EqualPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i - 2))))) + merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((inLow((i - 1)) > inClose((i - 2))) .and. (inClose(i) <= (inClose((i -  &
               2)) + ((Equal_factor * merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows)))))) .and. (inClose(i) >= (inClose((i - 2))  &
               - ((Equal_factor * merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         EqualPeriodTotal = EqualPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose((EqualTrailingIdx - 2)) -  &
            inOpen((EqualTrailingIdx - 2)))), merge((inHigh((EqualTrailingIdx - 2)) - inLow((EqualTrailingIdx - 2))),  &
            merge(((inHigh((EqualTrailingIdx - 2)) - merge(inClose((EqualTrailingIdx - 2)), inOpen((EqualTrailingIdx - 2)),  &
            (inClose((EqualTrailingIdx - 2)) >= inOpen((EqualTrailingIdx - 2))))) + (merge(inOpen((EqualTrailingIdx - 2)),  &
            inClose((EqualTrailingIdx - 2)), (inClose((EqualTrailingIdx - 2)) >= inOpen((EqualTrailingIdx - 2)))) -  &
            inLow((EqualTrailingIdx - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         i = i + 1
         EqualTrailingIdx = EqualTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (Equal_rangeType == TA_RangeType_HighLow) then
      EqualPeriodTotal = 0
      EqualTrailingIdx = startIdx - Equal_avgPeriod
      i = EqualTrailingIdx
      do while (i < startIdx)
         EqualPeriodTotal = EqualPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i - 2))))) + merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((inLow((i - 1)) > inClose((i - 2))) .and. (inClose(i) <= (inClose((i -  &
               2)) + ((Equal_factor * merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))) .and. (inClose(i) >= (inClose((i - 2)) -  &
               ((Equal_factor * merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         EqualPeriodTotal = EqualPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)) - merge(abs((inClose((EqualTrailingIdx - 2)) -  &
            inOpen((EqualTrailingIdx - 2)))), merge((inHigh((EqualTrailingIdx - 2)) - inLow((EqualTrailingIdx - 2))),  &
            merge(((inHigh((EqualTrailingIdx - 2)) - merge(inClose((EqualTrailingIdx - 2)), inOpen((EqualTrailingIdx - 2)),  &
            (inClose((EqualTrailingIdx - 2)) >= inOpen((EqualTrailingIdx - 2))))) + (merge(inOpen((EqualTrailingIdx - 2)),  &
            inClose((EqualTrailingIdx - 2)), (inClose((EqualTrailingIdx - 2)) >= inOpen((EqualTrailingIdx - 2)))) -  &
            inLow((EqualTrailingIdx - 2)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow  &
            == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)))
         i = i + 1
         EqualTrailingIdx = EqualTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (Equal_rangeType == TA_RangeType_Shadows) then
      EqualPeriodTotal = 0
      EqualTrailingIdx = startIdx - Equal_avgPeriod
      i = EqualTrailingIdx
      do while (i < startIdx)
         EqualPeriodTotal = EqualPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i - 2))))) + merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((inLow((i - 1)) > inClose((i - 2))) .and. (inClose(i) <= (inClose((i -  &
               2)) + ((Equal_factor * merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows)))))) .and. (inClose(i) >= (inClose((i - 2)) -  &
               ((Equal_factor * merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         EqualPeriodTotal = EqualPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody)) - merge(abs((inClose((EqualTrailingIdx - 2)) -  &
            inOpen((EqualTrailingIdx - 2)))), merge((inHigh((EqualTrailingIdx - 2)) - inLow((EqualTrailingIdx - 2))),  &
            merge(((inHigh((EqualTrailingIdx - 2)) - merge(inClose((EqualTrailingIdx - 2)), inOpen((EqualTrailingIdx - 2)),  &
            (inClose((EqualTrailingIdx - 2)) >= inOpen((EqualTrailingIdx - 2))))) + (merge(inOpen((EqualTrailingIdx - 2)),  &
            inClose((EqualTrailingIdx - 2)), (inClose((EqualTrailingIdx - 2)) >= inOpen((EqualTrailingIdx - 2)))) -  &
            inLow((EqualTrailingIdx - 2)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows  &
            == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)))
         i = i + 1
         EqualTrailingIdx = EqualTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      EqualPeriodTotal = 0
      EqualTrailingIdx = startIdx - Equal_avgPeriod
      i = EqualTrailingIdx
      do while (i < startIdx)
         EqualPeriodTotal = EqualPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i - 2))))) + merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((inLow((i - 1)) > inClose((i - 2))) .and. (inClose(i) <= (inClose((i -  &
               2)) + ((Equal_factor * merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType ==  &
               TA_RangeType_HighLow)), (Equal_rangeType == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (Equal_rangeType == TA_RangeType_Shadows)))))) .and. (inClose(i) >= (inClose((i - 2)) - ((Equal_factor *  &
               merge((EqualPeriodTotal / Equal_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
               2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
               inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
               2)))), real(0, dp), (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)),  &
               (Equal_rangeType == TA_RangeType_RealBody)), (Equal_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (Equal_rangeType == TA_RangeType_Shadows)))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         EqualPeriodTotal = EqualPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody)) - merge(abs((inClose((EqualTrailingIdx - 2)) - inOpen((EqualTrailingIdx - 2)))),  &
            merge((inHigh((EqualTrailingIdx - 2)) - inLow((EqualTrailingIdx - 2))), merge(((inHigh((EqualTrailingIdx - 2)) -  &
            merge(inClose((EqualTrailingIdx - 2)), inOpen((EqualTrailingIdx - 2)), (inClose((EqualTrailingIdx - 2)) >=  &
            inOpen((EqualTrailingIdx - 2))))) + (merge(inOpen((EqualTrailingIdx - 2)), inClose((EqualTrailingIdx - 2)),  &
            (inClose((EqualTrailingIdx - 2)) >= inOpen((EqualTrailingIdx - 2)))) - inLow((EqualTrailingIdx - 2)))), real(0, dp),  &
            (Equal_rangeType == TA_RangeType_Shadows)), (Equal_rangeType == TA_RangeType_HighLow)), (Equal_rangeType ==  &
            TA_RangeType_RealBody)))
         i = i + 1
         EqualTrailingIdx = EqualTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLSTICKSANDWICH

end module ta_func_cdlsticksandwich
