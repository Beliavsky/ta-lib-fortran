!> Piercing Pattern (Pattern Recognition): TA-Lib's TA_CDLPIERCING,
!> translated from its C source (src/ta_func/ta_CDLPIERCING.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlpiercing
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLPIERCING_Lookback, TA_CDLPIERCING

contains

integer function TA_CDLPIERCING_Lookback() result(ta_ret)
   integer :: BodyLong_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   ta_ret = BodyLong_avgPeriod + 1
   return
end function TA_CDLPIERCING_Lookback

integer function TA_CDLPIERCING(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: BodyLongPeriodTotal(0:2 - 1)
   integer :: i
   integer :: outIdx
   integer :: totIdx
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
   lookbackTotal = TA_CDLPIERCING_Lookback()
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
      BodyLongPeriodTotal(1) = 0
      BodyLongPeriodTotal(0) = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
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
      do
         if (((merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i - 1))))) + merge(1, 0, (inClose(i) >= inOpen(i)))) + merge(1, 0,  &
            (inOpen(i) < inLow((i - 1))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, ((((abs((inClose((i - 1)) - inOpen((i - 1)))) > ((BodyLong_factor *  &
               merge((BodyLongPeriodTotal(1) / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows)))) .and. (abs((inClose(i) - inOpen(i))) >  &
               ((BodyLong_factor * merge((BodyLongPeriodTotal(0) / BodyLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows))))) .and. (inClose(i) < inOpen((i - 1)))) .and. (inClose(i) > ieee_fma(abs((inClose((i - 1))  &
               - inOpen((i - 1)))), 0.5_dp, inClose((i - 1))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         do totIdx = 1, 0, -1
            BodyLongPeriodTotal(totIdx) = BodyLongPeriodTotal(totIdx) + (merge(abs((inClose((i - totIdx)) - inOpen((i -  &
               totIdx)))), merge((inHigh((i - totIdx)) - inLow((i - totIdx))), merge(((inHigh((i - totIdx)) - merge(inClose((i -  &
               totIdx)), inOpen((i - totIdx)), (inClose((i - totIdx)) >= inOpen((i - totIdx))))) + (merge(inOpen((i - totIdx)),  &
               inClose((i - totIdx)), (inClose((i - totIdx)) >= inOpen((i - totIdx)))) - inLow((i - totIdx)))), real(0, dp),  &
               (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
               (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - totIdx)) -  &
               inOpen((BodyLongTrailingIdx - totIdx)))), merge((inHigh((BodyLongTrailingIdx - totIdx)) -  &
               inLow((BodyLongTrailingIdx - totIdx))), merge(((inHigh((BodyLongTrailingIdx - totIdx)) -  &
               merge(inClose((BodyLongTrailingIdx - totIdx)), inOpen((BodyLongTrailingIdx - totIdx)),  &
               (inClose((BodyLongTrailingIdx - totIdx)) >= inOpen((BodyLongTrailingIdx - totIdx))))) +  &
               (merge(inOpen((BodyLongTrailingIdx - totIdx)), inClose((BodyLongTrailingIdx - totIdx)),  &
               (inClose((BodyLongTrailingIdx - totIdx)) >= inOpen((BodyLongTrailingIdx - totIdx)))) - inLow((BodyLongTrailingIdx  &
               - totIdx)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
               TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         end do
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (BodyLong_rangeType == TA_RangeType_HighLow) then
      BodyLongPeriodTotal(1) = 0
      BodyLongPeriodTotal(0) = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
            1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
            inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
            1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody))
         BodyLongPeriodTotal(0) = BodyLongPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
            (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i - 1))))) + merge(1, 0, (inClose(i) >= inOpen(i)))) + merge(1, 0,  &
            (inOpen(i) < inLow((i - 1))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, ((((abs((inClose((i - 1)) - inOpen((i - 1)))) > ((BodyLong_factor *  &
               merge((BodyLongPeriodTotal(1) / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows)))) .and. (abs((inClose(i) - inOpen(i))) >  &
               ((BodyLong_factor * merge((BodyLongPeriodTotal(0) / BodyLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows))))) .and. (inClose(i) < inOpen((i - 1)))) .and. (inClose(i) > ieee_fma(abs((inClose((i - 1))  &
               - inOpen((i - 1)))), 0.5_dp, inClose((i - 1))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         do totIdx = 1, 0, -1
            BodyLongPeriodTotal(totIdx) = BodyLongPeriodTotal(totIdx) + (merge(abs((inClose((i - totIdx)) - inOpen((i -  &
               totIdx)))), merge((inHigh((i - totIdx)) - inLow((i - totIdx))), merge(((inHigh((i - totIdx)) - merge(inClose((i -  &
               totIdx)), inOpen((i - totIdx)), (inClose((i - totIdx)) >= inOpen((i - totIdx))))) + (merge(inOpen((i - totIdx)),  &
               inClose((i - totIdx)), (inClose((i - totIdx)) >= inOpen((i - totIdx)))) - inLow((i - totIdx)))), real(0, dp),  &
               (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
               (TA_RangeType_HighLow == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - totIdx)) -  &
               inOpen((BodyLongTrailingIdx - totIdx)))), merge((inHigh((BodyLongTrailingIdx - totIdx)) -  &
               inLow((BodyLongTrailingIdx - totIdx))), merge(((inHigh((BodyLongTrailingIdx - totIdx)) -  &
               merge(inClose((BodyLongTrailingIdx - totIdx)), inOpen((BodyLongTrailingIdx - totIdx)),  &
               (inClose((BodyLongTrailingIdx - totIdx)) >= inOpen((BodyLongTrailingIdx - totIdx))))) +  &
               (merge(inOpen((BodyLongTrailingIdx - totIdx)), inClose((BodyLongTrailingIdx - totIdx)),  &
               (inClose((BodyLongTrailingIdx - totIdx)) >= inOpen((BodyLongTrailingIdx - totIdx)))) - inLow((BodyLongTrailingIdx  &
               - totIdx)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)))
         end do
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (BodyLong_rangeType == TA_RangeType_Shadows) then
      BodyLongPeriodTotal(1) = 0
      BodyLongPeriodTotal(0) = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal(1) = BodyLongPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i -  &
            1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >=  &
            inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i -  &
            1)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody))
         BodyLongPeriodTotal(0) = BodyLongPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)),  &
            (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i - 1))))) + merge(1, 0, (inClose(i) >= inOpen(i)))) + merge(1, 0,  &
            (inOpen(i) < inLow((i - 1))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, ((((abs((inClose((i - 1)) - inOpen((i - 1)))) > ((BodyLong_factor *  &
               merge((BodyLongPeriodTotal(1) / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows == TA_RangeType_Shadows)))) .and. (abs((inClose(i) - inOpen(i))) >  &
               ((BodyLong_factor * merge((BodyLongPeriodTotal(0) / BodyLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_Shadows ==  &
               TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows ==  &
               TA_RangeType_Shadows))))) .and. (inClose(i) < inOpen((i - 1)))) .and. (inClose(i) > ieee_fma(abs((inClose((i - 1))  &
               - inOpen((i - 1)))), 0.5_dp, inClose((i - 1))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         do totIdx = 1, 0, -1
            BodyLongPeriodTotal(totIdx) = BodyLongPeriodTotal(totIdx) + (merge(abs((inClose((i - totIdx)) - inOpen((i -  &
               totIdx)))), merge((inHigh((i - totIdx)) - inLow((i - totIdx))), merge(((inHigh((i - totIdx)) - merge(inClose((i -  &
               totIdx)), inOpen((i - totIdx)), (inClose((i - totIdx)) >= inOpen((i - totIdx))))) + (merge(inOpen((i - totIdx)),  &
               inClose((i - totIdx)), (inClose((i - totIdx)) >= inOpen((i - totIdx)))) - inLow((i - totIdx)))), real(0, dp),  &
               (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
               (TA_RangeType_Shadows == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - totIdx)) -  &
               inOpen((BodyLongTrailingIdx - totIdx)))), merge((inHigh((BodyLongTrailingIdx - totIdx)) -  &
               inLow((BodyLongTrailingIdx - totIdx))), merge(((inHigh((BodyLongTrailingIdx - totIdx)) -  &
               merge(inClose((BodyLongTrailingIdx - totIdx)), inOpen((BodyLongTrailingIdx - totIdx)),  &
               (inClose((BodyLongTrailingIdx - totIdx)) >= inOpen((BodyLongTrailingIdx - totIdx))))) +  &
               (merge(inOpen((BodyLongTrailingIdx - totIdx)), inClose((BodyLongTrailingIdx - totIdx)),  &
               (inClose((BodyLongTrailingIdx - totIdx)) >= inOpen((BodyLongTrailingIdx - totIdx)))) - inLow((BodyLongTrailingIdx  &
               - totIdx)))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
               TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)))
         end do
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyLongPeriodTotal(1) = 0
      BodyLongPeriodTotal(0) = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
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
      do
         if (((merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i - 1))))) + merge(1, 0, (inClose(i) >= inOpen(i)))) + merge(1, 0,  &
            (inOpen(i) < inLow((i - 1))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, ((((abs((inClose((i - 1)) - inOpen((i - 1)))) > ((BodyLong_factor *  &
               merge((BodyLongPeriodTotal(1) / BodyLong_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType ==  &
               TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (BodyLong_rangeType == TA_RangeType_Shadows)))) .and. (abs((inClose(i) - inOpen(i))) >  &
               ((BodyLong_factor * merge((BodyLongPeriodTotal(0) / BodyLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType ==  &
               TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType ==  &
               TA_RangeType_Shadows))))) .and. (inClose(i) < inOpen((i - 1)))) .and. (inClose(i) > ieee_fma(abs((inClose((i - 1))  &
               - inOpen((i - 1)))), 0.5_dp, inClose((i - 1))))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         do totIdx = 1, 0, -1
            BodyLongPeriodTotal(totIdx) = BodyLongPeriodTotal(totIdx) + (merge(abs((inClose((i - totIdx)) - inOpen((i -  &
               totIdx)))), merge((inHigh((i - totIdx)) - inLow((i - totIdx))), merge(((inHigh((i - totIdx)) - merge(inClose((i -  &
               totIdx)), inOpen((i - totIdx)), (inClose((i - totIdx)) >= inOpen((i - totIdx))))) + (merge(inOpen((i - totIdx)),  &
               inClose((i - totIdx)), (inClose((i - totIdx)) >= inOpen((i - totIdx)))) - inLow((i - totIdx)))), real(0, dp),  &
               (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType  &
               == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - totIdx)) - inOpen((BodyLongTrailingIdx -  &
               totIdx)))), merge((inHigh((BodyLongTrailingIdx - totIdx)) - inLow((BodyLongTrailingIdx - totIdx))),  &
               merge(((inHigh((BodyLongTrailingIdx - totIdx)) - merge(inClose((BodyLongTrailingIdx - totIdx)),  &
               inOpen((BodyLongTrailingIdx - totIdx)), (inClose((BodyLongTrailingIdx - totIdx)) >= inOpen((BodyLongTrailingIdx -  &
               totIdx))))) + (merge(inOpen((BodyLongTrailingIdx - totIdx)), inClose((BodyLongTrailingIdx - totIdx)),  &
               (inClose((BodyLongTrailingIdx - totIdx)) >= inOpen((BodyLongTrailingIdx - totIdx)))) - inLow((BodyLongTrailingIdx  &
               - totIdx)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType ==  &
               TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)))
         end do
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLPIERCING

end module ta_func_cdlpiercing
