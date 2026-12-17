!> Dark Cloud Cover (Pattern Recognition): TA-Lib's TA_CDLDARKCLOUDCOVER,
!> translated from its C source (src/ta_func/ta_CDLDARKCLOUDCOVER.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdldarkcloudcover
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLDARKCLOUDCOVER_Lookback, TA_CDLDARKCLOUDCOVER

contains

integer function TA_CDLDARKCLOUDCOVER_Lookback(optInPenetration) result(ta_ret)
   real(dp), value :: optInPenetration
   integer :: BodyLong_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   if (optInPenetration == (-4e+37_dp)) then
      optInPenetration = 0.5_dp
   else if (.not. ((optInPenetration >= 0e0_dp) .and. (optInPenetration <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = BodyLong_avgPeriod + 1
   return
end function TA_CDLDARKCLOUDCOVER_Lookback

integer function TA_CDLDARKCLOUDCOVER(startIdx, endIdx, inOpen, inHigh, inLow, inClose, optInPenetration, outBegIdx, outNBElement, &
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
   real(dp) :: BodyLongPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: BodyLongTrailingIdx
   integer :: lookbackTotal
   integer :: BodyLong_rangeType
   integer :: BodyLong_avgPeriod
   real(dp) :: BodyLong_factor
   ta_ret = 0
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
   if (optInPenetration == (-4e+37_dp)) then
      optInPenetration = 0.5_dp
   else if (.not. ((optInPenetration >= 0e0_dp) .and. (optInPenetration <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_CDLDARKCLOUDCOVER_Lookback(optInPenetration)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (BodyLong_rangeType == TA_RangeType_RealBody) then
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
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
         if (((merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) + merge(1, 0,  &
            (inOpen(i) > inHigh((i - 1))))) == 3) then
            outInteger(outIdx) = iand((-100), (-merge(1, 0, (((abs((inClose((i - 1)) - inOpen((i - 1)))) > ((BodyLong_factor *  &
               merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows)))) .and. (inClose(i) > inOpen((i - 1))))  &
               .and. (inClose(i) < (inClose((i - 1)) - (abs((inClose((i - 1)) - inOpen((i - 1)))) * optInPenetration)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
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
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (BodyLong_rangeType == TA_RangeType_HighLow) then
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) + merge(1, 0,  &
            (inOpen(i) > inHigh((i - 1))))) == 3) then
            outInteger(outIdx) = iand((-100), (-merge(1, 0, (((abs((inClose((i - 1)) - inOpen((i - 1)))) > ((BodyLong_factor *  &
               merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))) .and. (inClose(i) > inOpen((i - 1))))  &
               .and. (inClose(i) < (inClose((i - 1)) - (abs((inClose((i - 1)) - inOpen((i - 1)))) * optInPenetration)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - 1)) -  &
            inOpen((BodyLongTrailingIdx - 1)))), merge((inHigh((BodyLongTrailingIdx - 1)) - inLow((BodyLongTrailingIdx - 1))),  &
            merge(((inHigh((BodyLongTrailingIdx - 1)) - merge(inClose((BodyLongTrailingIdx - 1)), inOpen((BodyLongTrailingIdx -  &
            1)), (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1))))) + (merge(inOpen((BodyLongTrailingIdx  &
            - 1)), inClose((BodyLongTrailingIdx - 1)), (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1))))  &
            - inLow((BodyLongTrailingIdx - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (BodyLong_rangeType == TA_RangeType_Shadows) then
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) + merge(1, 0,  &
            (inOpen(i) > inHigh((i - 1))))) == 3) then
            outInteger(outIdx) = iand((-100), (-merge(1, 0, (((abs((inClose((i - 1)) - inOpen((i - 1)))) > ((BodyLong_factor *  &
               merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows)))) .and. (inClose(i) > inOpen((i - 1))))  &
               .and. (inClose(i) < (inClose((i - 1)) - (abs((inClose((i - 1)) - inOpen((i - 1)))) * optInPenetration)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - 1)) -  &
            inOpen((BodyLongTrailingIdx - 1)))), merge((inHigh((BodyLongTrailingIdx - 1)) - inLow((BodyLongTrailingIdx - 1))),  &
            merge(((inHigh((BodyLongTrailingIdx - 1)) - merge(inClose((BodyLongTrailingIdx - 1)), inOpen((BodyLongTrailingIdx -  &
            1)), (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1))))) + (merge(inOpen((BodyLongTrailingIdx  &
            - 1)), inClose((BodyLongTrailingIdx - 1)), (inClose((BodyLongTrailingIdx - 1)) >= inOpen((BodyLongTrailingIdx - 1))))  &
            - inLow((BodyLongTrailingIdx - 1)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
            (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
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
         if (((merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) + merge(1, 0,  &
            (inOpen(i) > inHigh((i - 1))))) == 3) then
            outInteger(outIdx) = iand((-100), (-merge(1, 0, (((abs((inClose((i - 1)) - inOpen((i - 1)))) > ((BodyLong_factor *  &
               merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType ==  &
               TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (BodyLong_rangeType == TA_RangeType_Shadows)))) .and. (inClose(i) > inOpen((i - 1)))) .and.  &
               (inClose(i) < (inClose((i - 1)) - (abs((inClose((i - 1)) - inOpen((i - 1)))) * optInPenetration)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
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
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLDARKCLOUDCOVER

end module ta_func_cdldarkcloudcover
