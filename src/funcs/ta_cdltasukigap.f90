!> Tasuki Gap (Pattern Recognition): TA-Lib's TA_CDLTASUKIGAP,
!> translated from its C source (src/ta_func/ta_CDLTASUKIGAP.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdltasukigap
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLTASUKIGAP_Lookback, TA_CDLTASUKIGAP

contains

integer function TA_CDLTASUKIGAP_Lookback() result(ta_ret)
   integer :: Near_avgPeriod
   ta_ret = 0
   Near_avgPeriod = TA_Globals%candleSettings(TA_Near)%avgPeriod
   ta_ret = Near_avgPeriod + 2
   return
end function TA_CDLTASUKIGAP_Lookback

integer function TA_CDLTASUKIGAP(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   lookbackTotal = TA_CDLTASUKIGAP_Lookback()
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
      NearTrailingIdx = startIdx - Near_avgPeriod
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
            1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, ((((inOpen((i - 1)) > inOpen((i - 2))) .and. (inOpen((i - 1)) > inClose((i - 2)))) .and. (inClose((i -  &
            1)) > inOpen((i - 2)))) .and. (inClose((i - 1)) > inClose((i - 2))))) + merge(1, 0, (inClose((i - 1)) >= inOpen((i -  &
            1))))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1)))) * 100), (-merge(1, 0, (((((inOpen(i)  &
               < inClose((i - 1))) .and. (inOpen(i) > inOpen((i - 1)))) .and. (inClose(i) < inOpen((i - 1)))) .and. ((inClose(i)  &
               > inClose((i - 2))) .and. (inClose(i) > inOpen((i - 2))))) .and. (abs((abs((inClose((i - 1)) - inOpen((i - 1)))) -  &
               abs((inClose(i) - inOpen(i))))) < ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i  &
               - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i -  &
               1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
               TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows))))))))
            outIdx = outIdx + 1
         else if (((merge(1, 0, ((((inOpen((i - 1)) < inOpen((i - 2))) .and. (inOpen((i - 1)) < inClose((i - 2)))) .and.  &
            (inClose((i - 1)) < inOpen((i - 2)))) .and. (inClose((i - 1)) < inClose((i - 2))))) + merge(1, 0, (.not. (inClose((i  &
            - 1)) >= inOpen((i - 1)))))) + merge(1, 0, (inClose(i) >= inOpen(i)))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1)))) * 100), (-merge(1, 0, (((((inOpen(i)  &
               < inOpen((i - 1))) .and. (inOpen(i) > inClose((i - 1)))) .and. (inClose(i) > inOpen((i - 1)))) .and. ((inClose(i)  &
               < inClose((i - 2))) .and. (inClose(i) < inOpen((i - 2))))) .and. (abs((abs((inClose((i - 1)) - inOpen((i - 1)))) -  &
               abs((inClose(i) - inOpen(i))))) < ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i  &
               - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i -  &
               1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
               TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i  &
            - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose((NearTrailingIdx - 1)) -  &
            inOpen((NearTrailingIdx - 1)))), merge((inHigh((NearTrailingIdx - 1)) - inLow((NearTrailingIdx - 1))),  &
            merge(((inHigh((NearTrailingIdx - 1)) - merge(inClose((NearTrailingIdx - 1)), inOpen((NearTrailingIdx - 1)),  &
            (inClose((NearTrailingIdx - 1)) >= inOpen((NearTrailingIdx - 1))))) + (merge(inOpen((NearTrailingIdx - 1)),  &
            inClose((NearTrailingIdx - 1)), (inClose((NearTrailingIdx - 1)) >= inOpen((NearTrailingIdx - 1)))) -  &
            inLow((NearTrailingIdx - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
            == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         i = i + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (Near_rangeType == TA_RangeType_HighLow) then
      NearPeriodTotal = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
            1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, ((((inOpen((i - 1)) > inOpen((i - 2))) .and. (inOpen((i - 1)) > inClose((i - 2)))) .and. (inClose((i -  &
            1)) > inOpen((i - 2)))) .and. (inClose((i - 1)) > inClose((i - 2))))) + merge(1, 0, (inClose((i - 1)) >= inOpen((i -  &
            1))))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1)))) * 100), (-merge(1, 0, (((((inOpen(i)  &
               < inClose((i - 1))) .and. (inOpen(i) > inOpen((i - 1)))) .and. (inClose(i) < inOpen((i - 1)))) .and. ((inClose(i)  &
               > inClose((i - 2))) .and. (inClose(i) > inOpen((i - 2))))) .and. (abs((abs((inClose((i - 1)) - inOpen((i - 1)))) -  &
               abs((inClose(i) - inOpen(i))))) < ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i  &
               - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i -  &
               1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
               TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows))))))))
            outIdx = outIdx + 1
         else if (((merge(1, 0, ((((inOpen((i - 1)) < inOpen((i - 2))) .and. (inOpen((i - 1)) < inClose((i - 2)))) .and.  &
            (inClose((i - 1)) < inOpen((i - 2)))) .and. (inClose((i - 1)) < inClose((i - 2))))) + merge(1, 0, (.not. (inClose((i  &
            - 1)) >= inOpen((i - 1)))))) + merge(1, 0, (inClose(i) >= inOpen(i)))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1)))) * 100), (-merge(1, 0, (((((inOpen(i)  &
               < inOpen((i - 1))) .and. (inOpen(i) > inClose((i - 1)))) .and. (inClose(i) > inOpen((i - 1)))) .and. ((inClose(i)  &
               < inClose((i - 2))) .and. (inClose(i) < inOpen((i - 2))))) .and. (abs((abs((inClose((i - 1)) - inOpen((i - 1)))) -  &
               abs((inClose(i) - inOpen(i))))) < ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i  &
               - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i -  &
               1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
               TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows))))))))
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
         i = i + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (Near_rangeType == TA_RangeType_Shadows) then
      NearPeriodTotal = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
            1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, ((((inOpen((i - 1)) > inOpen((i - 2))) .and. (inOpen((i - 1)) > inClose((i - 2)))) .and. (inClose((i -  &
            1)) > inOpen((i - 2)))) .and. (inClose((i - 1)) > inClose((i - 2))))) + merge(1, 0, (inClose((i - 1)) >= inOpen((i -  &
            1))))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1)))) * 100), (-merge(1, 0, (((((inOpen(i)  &
               < inClose((i - 1))) .and. (inOpen(i) > inOpen((i - 1)))) .and. (inClose(i) < inOpen((i - 1)))) .and. ((inClose(i)  &
               > inClose((i - 2))) .and. (inClose(i) > inOpen((i - 2))))) .and. (abs((abs((inClose((i - 1)) - inOpen((i - 1)))) -  &
               abs((inClose(i) - inOpen(i))))) < ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i  &
               - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i -  &
               1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_Shadows ==  &
               TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows ==  &
               TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows ==  &
               TA_RangeType_Shadows))))))))
            outIdx = outIdx + 1
         else if (((merge(1, 0, ((((inOpen((i - 1)) < inOpen((i - 2))) .and. (inOpen((i - 1)) < inClose((i - 2)))) .and.  &
            (inClose((i - 1)) < inOpen((i - 2)))) .and. (inClose((i - 1)) < inClose((i - 2))))) + merge(1, 0, (.not. (inClose((i  &
            - 1)) >= inOpen((i - 1)))))) + merge(1, 0, (inClose(i) >= inOpen(i)))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1)))) * 100), (-merge(1, 0, (((((inOpen(i)  &
               < inOpen((i - 1))) .and. (inOpen(i) > inClose((i - 1)))) .and. (inClose(i) > inOpen((i - 1)))) .and. ((inClose(i)  &
               < inClose((i - 2))) .and. (inClose(i) < inOpen((i - 2))))) .and. (abs((abs((inClose((i - 1)) - inOpen((i - 1)))) -  &
               abs((inClose(i) - inOpen(i))))) < ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i  &
               - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i -  &
               1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_Shadows ==  &
               TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows ==  &
               TA_RangeType_RealBody)), (Near_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows ==  &
               TA_RangeType_Shadows))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         NearPeriodTotal = NearPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i  &
            - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody)) - merge(abs((inClose((NearTrailingIdx - 1)) -  &
            inOpen((NearTrailingIdx - 1)))), merge((inHigh((NearTrailingIdx - 1)) - inLow((NearTrailingIdx - 1))),  &
            merge(((inHigh((NearTrailingIdx - 1)) - merge(inClose((NearTrailingIdx - 1)), inOpen((NearTrailingIdx - 1)),  &
            (inClose((NearTrailingIdx - 1)) >= inOpen((NearTrailingIdx - 1))))) + (merge(inOpen((NearTrailingIdx - 1)),  &
            inClose((NearTrailingIdx - 1)), (inClose((NearTrailingIdx - 1)) >= inOpen((NearTrailingIdx - 1)))) -  &
            inLow((NearTrailingIdx - 1)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows  &
            == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)))
         i = i + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      NearPeriodTotal = 0
      NearTrailingIdx = startIdx - Near_avgPeriod
      i = NearTrailingIdx
      do while (i < startIdx)
         NearPeriodTotal = NearPeriodTotal + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
            1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
            (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
            (Near_rangeType == TA_RangeType_Shadows)), (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType ==  &
            TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, ((((inOpen((i - 1)) > inOpen((i - 2))) .and. (inOpen((i - 1)) > inClose((i - 2)))) .and. (inClose((i -  &
            1)) > inOpen((i - 2)))) .and. (inClose((i - 1)) > inClose((i - 2))))) + merge(1, 0, (inClose((i - 1)) >= inOpen((i -  &
            1))))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1)))) * 100), (-merge(1, 0, (((((inOpen(i)  &
               < inClose((i - 1))) .and. (inOpen(i) > inOpen((i - 1)))) .and. (inClose(i) < inOpen((i - 1)))) .and. ((inClose(i)  &
               > inClose((i - 2))) .and. (inClose(i) > inOpen((i - 2))))) .and. (abs((abs((inClose((i - 1)) - inOpen((i - 1)))) -  &
               abs((inClose(i) - inOpen(i))))) < ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i  &
               - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i -  &
               1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)),  &
               (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /=  &
               0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType == TA_RangeType_Shadows))))))))
            outIdx = outIdx + 1
         else if (((merge(1, 0, ((((inOpen((i - 1)) < inOpen((i - 2))) .and. (inOpen((i - 1)) < inClose((i - 2)))) .and.  &
            (inClose((i - 1)) < inOpen((i - 2)))) .and. (inClose((i - 1)) < inClose((i - 2))))) + merge(1, 0, (.not. (inClose((i  &
            - 1)) >= inOpen((i - 1)))))) + merge(1, 0, (inClose(i) >= inOpen(i)))) == 3) then
            outInteger(outIdx) = iand((merge(1, (-1), (inClose((i - 1)) >= inOpen((i - 1)))) * 100), (-merge(1, 0, (((((inOpen(i)  &
               < inOpen((i - 1))) .and. (inOpen(i) > inClose((i - 1)))) .and. (inClose(i) > inOpen((i - 1)))) .and. ((inClose(i)  &
               < inClose((i - 2))) .and. (inClose(i) < inOpen((i - 2))))) .and. (abs((abs((inClose((i - 1)) - inOpen((i - 1)))) -  &
               abs((inClose(i) - inOpen(i))))) < ((Near_factor * merge((NearPeriodTotal / Near_avgPeriod), merge(abs((inClose((i  &
               - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i -  &
               1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (Near_rangeType == TA_RangeType_Shadows)),  &
               (Near_rangeType == TA_RangeType_HighLow)), (Near_rangeType == TA_RangeType_RealBody)), (Near_avgPeriod /=  &
               0.0_dp))) / merge(2.0_dp, 1.0_dp, (Near_rangeType == TA_RangeType_Shadows))))))))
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
         i = i + 1
         NearTrailingIdx = NearTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLTASUKIGAP

end module ta_func_cdltasukigap
