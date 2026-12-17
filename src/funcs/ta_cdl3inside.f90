!> Three Inside Up/Down (Pattern Recognition): TA-Lib's TA_CDL3INSIDE,
!> translated from its C source (src/ta_func/ta_CDL3INSIDE.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdl3inside
use ta_common
use ta_defs
implicit none
private
public :: TA_CDL3INSIDE_Lookback, TA_CDL3INSIDE

contains

integer function TA_CDL3INSIDE_Lookback() result(ta_ret)
   integer :: BodyLong_avgPeriod
   integer :: BodyShort_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyShort_avgPeriod = TA_Globals%candleSettings(TA_BodyShort)%avgPeriod
   ta_ret = merge(BodyShort_avgPeriod, BodyLong_avgPeriod, (BodyShort_avgPeriod > BodyLong_avgPeriod)) + 2
   return
end function TA_CDL3INSIDE_Lookback

integer function TA_CDL3INSIDE(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: BodyShortPeriodTotal
   real(dp) :: BodyLongPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: BodyShortTrailingIdx
   integer :: BodyLongTrailingIdx
   integer :: lookbackTotal
   integer :: BodyLong_rangeType
   integer :: BodyLong_avgPeriod
   real(dp) :: BodyLong_factor
   integer :: BodyShort_rangeType
   integer :: BodyShort_avgPeriod
   real(dp) :: BodyShort_factor
   ta_ret = 0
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
   lookbackTotal = TA_CDL3INSIDE_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if ((BodyLong_rangeType == TA_RangeType_RealBody) .and. (BodyShort_rangeType == TA_RangeType_RealBody)) then
      BodyLongPeriodTotal = 0
      BodyShortPeriodTotal = 0
      BodyLongTrailingIdx = (startIdx - 2) - BodyLong_avgPeriod
      BodyShortTrailingIdx = (startIdx - 1) - BodyShort_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < (startIdx - 2))
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyShortTrailingIdx
      do while (i < (startIdx - 1))
         BodyShortPeriodTotal = BodyShortPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (((inClose((i - 1)) < inClose((i - 2))) .or. (inClose((i - 1)) < inOpen((i - 2)))) .and. ((inOpen((i -  &
            1)) < inClose((i - 2))) .or. (inOpen((i - 1)) < inOpen((i - 2)))))) + merge(1, 0, (((inClose((i - 1)) > inClose((i -  &
            2))) .or. (inClose((i - 1)) > inOpen((i - 2)))) .and. ((inOpen((i - 1)) > inClose((i - 2))) .or. (inOpen((i - 1)) >  &
            inOpen((i - 2))))))) + merge(1, 0, ((((inClose((i - 2)) >= inOpen((i - 2))) .and. (.not. (inClose(i) >= inOpen(i))))  &
            .and. (inClose(i) < inOpen((i - 2)))) .or. (((.not. (inClose((i - 2)) >= inOpen((i - 2)))) .and. (inClose(i) >=  &
            inOpen(i))) .and. (inClose(i) > inOpen((i - 2))))))) == 3) then
            outInteger(outIdx) = iand(((-merge(1, (-1), (inClose((i - 2)) >= inOpen((i - 2))))) * 100), (-merge(1, 0,  &
               ((abs((inClose((i - 2)) - inOpen((i - 2)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), &
               merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2))  &
               - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)),  &
               inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody  &
               == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
               TA_RangeType_Shadows)))) .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) <= ((BodyShort_factor *  &
               merge((BodyShortPeriodTotal / BodyShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyShort_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))))))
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
         BodyShortPeriodTotal = BodyShortPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose(BodyShortTrailingIdx) -  &
            inOpen(BodyShortTrailingIdx))), merge((inHigh(BodyShortTrailingIdx) - inLow(BodyShortTrailingIdx)),  &
            merge(((inHigh(BodyShortTrailingIdx) - merge(inClose(BodyShortTrailingIdx), inOpen(BodyShortTrailingIdx),  &
            (inClose(BodyShortTrailingIdx) >= inOpen(BodyShortTrailingIdx)))) + (merge(inOpen(BodyShortTrailingIdx),  &
            inClose(BodyShortTrailingIdx), (inClose(BodyShortTrailingIdx) >= inOpen(BodyShortTrailingIdx))) -  &
            inLow(BodyShortTrailingIdx))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
            == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         BodyShortTrailingIdx = BodyShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyLongPeriodTotal = 0
      BodyShortPeriodTotal = 0
      BodyLongTrailingIdx = (startIdx - 2) - BodyLong_avgPeriod
      BodyShortTrailingIdx = (startIdx - 1) - BodyShort_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < (startIdx - 2))
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)),  &
            (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = BodyShortTrailingIdx
      do while (i < (startIdx - 1))
         BodyShortPeriodTotal = BodyShortPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
            merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i),  &
            (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)),  &
            (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((merge(1, 0, (((inClose((i - 1)) < inClose((i - 2))) .or. (inClose((i - 1)) < inOpen((i - 2)))) .and. ((inOpen((i -  &
            1)) < inClose((i - 2))) .or. (inOpen((i - 1)) < inOpen((i - 2)))))) + merge(1, 0, (((inClose((i - 1)) > inClose((i -  &
            2))) .or. (inClose((i - 1)) > inOpen((i - 2)))) .and. ((inOpen((i - 1)) > inClose((i - 2))) .or. (inOpen((i - 1)) >  &
            inOpen((i - 2))))))) + merge(1, 0, ((((inClose((i - 2)) >= inOpen((i - 2))) .and. (.not. (inClose(i) >= inOpen(i))))  &
            .and. (inClose(i) < inOpen((i - 2)))) .or. (((.not. (inClose((i - 2)) >= inOpen((i - 2)))) .and. (inClose(i) >=  &
            inOpen(i))) .and. (inClose(i) > inOpen((i - 2))))))) == 3) then
            outInteger(outIdx) = iand(((-merge(1, (-1), (inClose((i - 2)) >= inOpen((i - 2))))) * 100), (-merge(1, 0,  &
               ((abs((inClose((i - 2)) - inOpen((i - 2)))) > ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), &
               merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2))  &
               - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)),  &
               inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (BodyLong_rangeType ==  &
               TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType ==  &
               TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType ==  &
               TA_RangeType_Shadows)))) .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) <= ((BodyShort_factor *  &
               merge((BodyShortPeriodTotal / BodyShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
               merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
               (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i  &
               - 1)))) - inLow((i - 1)))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType ==  &
               TA_RangeType_HighLow)), (BodyShort_rangeType == TA_RangeType_RealBody)), (BodyShort_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (BodyShort_rangeType == TA_RangeType_Shadows))))))))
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
         BodyShortPeriodTotal = BodyShortPeriodTotal + (merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
            inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
            dp), (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)),  &
            (BodyShort_rangeType == TA_RangeType_RealBody)) - merge(abs((inClose(BodyShortTrailingIdx) -  &
            inOpen(BodyShortTrailingIdx))), merge((inHigh(BodyShortTrailingIdx) - inLow(BodyShortTrailingIdx)),  &
            merge(((inHigh(BodyShortTrailingIdx) - merge(inClose(BodyShortTrailingIdx), inOpen(BodyShortTrailingIdx),  &
            (inClose(BodyShortTrailingIdx) >= inOpen(BodyShortTrailingIdx)))) + (merge(inOpen(BodyShortTrailingIdx),  &
            inClose(BodyShortTrailingIdx), (inClose(BodyShortTrailingIdx) >= inOpen(BodyShortTrailingIdx))) -  &
            inLow(BodyShortTrailingIdx))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType ==  &
            TA_RangeType_HighLow)), (BodyShort_rangeType == TA_RangeType_RealBody)))
         i = i + 1
         BodyLongTrailingIdx = BodyLongTrailingIdx + 1
         BodyShortTrailingIdx = BodyShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDL3INSIDE

end module ta_func_cdl3inside
