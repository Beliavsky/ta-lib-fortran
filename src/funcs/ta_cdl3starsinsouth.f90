!> Three Stars In The South (Pattern Recognition): TA-Lib's TA_CDL3STARSINSOUTH,
!> translated from its C source (src/ta_func/ta_CDL3STARSINSOUTH.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdl3starsinsouth
use ta_common
use ta_defs
implicit none
private
public :: TA_CDL3STARSINSOUTH_Lookback, TA_CDL3STARSINSOUTH

contains

integer function TA_CDL3STARSINSOUTH_Lookback() result(ta_ret)
   integer :: BodyLong_avgPeriod
   integer :: BodyShort_avgPeriod
   integer :: ShadowLong_avgPeriod
   integer :: ShadowVeryShort_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyShort_avgPeriod = TA_Globals%candleSettings(TA_BodyShort)%avgPeriod
   ShadowLong_avgPeriod = TA_Globals%candleSettings(TA_ShadowLong)%avgPeriod
   ShadowVeryShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryShort)%avgPeriod
   ta_ret = merge(merge(ShadowVeryShort_avgPeriod, ShadowLong_avgPeriod, (ShadowVeryShort_avgPeriod > ShadowLong_avgPeriod)),  &
      merge(BodyLong_avgPeriod, BodyShort_avgPeriod, (BodyLong_avgPeriod > BodyShort_avgPeriod)),  &
      (merge(ShadowVeryShort_avgPeriod, ShadowLong_avgPeriod, (ShadowVeryShort_avgPeriod > ShadowLong_avgPeriod)) >  &
      merge(BodyLong_avgPeriod, BodyShort_avgPeriod, (BodyLong_avgPeriod > BodyShort_avgPeriod)))) + 2
   return
end function TA_CDL3STARSINSOUTH_Lookback

integer function TA_CDL3STARSINSOUTH(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: BodyLongPeriodTotal
   real(dp) :: BodyShortPeriodTotal
   real(dp) :: ShadowLongPeriodTotal
   real(dp) :: ShadowVeryShortPeriodTotal(0:2 - 1)
   real(dp) :: ShadowVeryShortPeriodTotalRange0
   real(dp) :: ShadowVeryShortPeriodTotalTrailRange0
   real(dp) :: ShadowVeryShortPeriodTotalRange1
   real(dp) :: ShadowVeryShortPeriodTotalTrailRange1
   integer :: i
   integer :: outIdx
   integer :: BodyLongTrailingIdx
   integer :: BodyShortTrailingIdx
   integer :: ShadowLongTrailingIdx
   integer :: ShadowVeryShortTrailingIdx
   integer :: lookbackTotal
   integer :: BodyLong_rangeType
   integer :: BodyLong_avgPeriod
   real(dp) :: BodyLong_factor
   integer :: BodyShort_rangeType
   integer :: BodyShort_avgPeriod
   real(dp) :: BodyShort_factor
   integer :: ShadowLong_rangeType
   integer :: ShadowLong_avgPeriod
   real(dp) :: ShadowLong_factor
   integer :: ShadowVeryShort_rangeType
   integer :: ShadowVeryShort_avgPeriod
   real(dp) :: ShadowVeryShort_factor
   ta_ret = 0
   BodyLong_rangeType = TA_Globals%candleSettings(TA_BodyLong)%rangeType
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyLong_factor = TA_Globals%candleSettings(TA_BodyLong)%factor
   BodyShort_rangeType = TA_Globals%candleSettings(TA_BodyShort)%rangeType
   BodyShort_avgPeriod = TA_Globals%candleSettings(TA_BodyShort)%avgPeriod
   BodyShort_factor = TA_Globals%candleSettings(TA_BodyShort)%factor
   ShadowLong_rangeType = TA_Globals%candleSettings(TA_ShadowLong)%rangeType
   ShadowLong_avgPeriod = TA_Globals%candleSettings(TA_ShadowLong)%avgPeriod
   ShadowLong_factor = TA_Globals%candleSettings(TA_ShadowLong)%factor
   ShadowVeryShort_rangeType = TA_Globals%candleSettings(TA_ShadowVeryShort)%rangeType
   ShadowVeryShort_avgPeriod = TA_Globals%candleSettings(TA_ShadowVeryShort)%avgPeriod
   ShadowVeryShort_factor = TA_Globals%candleSettings(TA_ShadowVeryShort)%factor
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   lookbackTotal = TA_CDL3STARSINSOUTH_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if ((((BodyLong_rangeType == TA_RangeType_RealBody) .and. (BodyShort_rangeType == TA_RangeType_RealBody)) .and.  &
      (ShadowLong_rangeType == TA_RangeType_RealBody)) .and. (ShadowVeryShort_rangeType == TA_RangeType_HighLow)) then
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      ShadowLongPeriodTotal = 0
      ShadowLongTrailingIdx = startIdx - ShadowLong_avgPeriod
      ShadowVeryShortPeriodTotal(1) = 0
      ShadowVeryShortPeriodTotal(0) = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      BodyShortPeriodTotal = 0
      BodyShortTrailingIdx = startIdx - BodyShort_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowLongTrailingIdx
      do while (i < startIdx)
         ShadowLongPeriodTotal = ShadowLongPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2))  &
            - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i  &
            - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))),  &
            real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(0) = ShadowVeryShortPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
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
      ShadowVeryShortPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
         1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
         (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
         (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow  &
         == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalTrailRange1 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 1)) -  &
         inOpen((ShadowVeryShortTrailingIdx - 1)))), merge((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
         inLow((ShadowVeryShortTrailingIdx - 1))), merge(((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
         merge(inClose((ShadowVeryShortTrailingIdx - 1)), inOpen((ShadowVeryShortTrailingIdx - 1)),  &
         (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1))))) +  &
         (merge(inOpen((ShadowVeryShortTrailingIdx - 1)), inClose((ShadowVeryShortTrailingIdx - 1)),  &
         (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1)))) -  &
         inLow((ShadowVeryShortTrailingIdx - 1)))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)),  &
         (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i - 2))))) + merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i -  &
            1)))))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((((((((((((abs((inClose((i - 2)) - inOpen((i - 2)))) >  &
               ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i -  &
               2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows)))) .and. ((merge(inOpen((i - 2)), inClose((i  &
               - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2))) > ((ShadowLong_factor *  &
               merge((ShadowLongPeriodTotal / ShadowLong_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))),  &
               merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)),  &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody  &
               == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (ShadowLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and. (abs((inClose((i - 1)) - inOpen((i  &
               - 1)))) < abs((inClose((i - 2)) - inOpen((i - 2)))))) .and. (inOpen((i - 1)) > inClose((i - 2)))) .and. (inOpen((i  &
               - 1)) <= inHigh((i - 2)))) .and. (inLow((i - 1)) < inClose((i - 2)))) .and. (inLow((i - 1)) >= inLow((i - 2))))  &
               .and. ((merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1))) >  &
               ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(1) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1))  &
               - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)),  &
               inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp), (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
               TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
               TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) < ((BodyShort_factor * merge((BodyShortPeriodTotal  &
               / BodyShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
               merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
               TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyShort_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and. ((merge(inOpen(i), inClose(i),  &
               (inClose(i) >= inOpen(i))) - inLow(i)) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(0) /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
               merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp)))  &
               / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. ((inHigh(i) - merge(inClose(i),  &
               inOpen(i), (inClose(i) >= inOpen(i)))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(0) /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
               merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
               TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp)))  &
               / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. (inLow(i) > inLow((i - 1))))  &
               .and. (inHigh(i) < inHigh((i - 1)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - 2)) -  &
            inOpen((BodyLongTrailingIdx - 2)))), merge((inHigh((BodyLongTrailingIdx - 2)) - inLow((BodyLongTrailingIdx - 2))),  &
            merge(((inHigh((BodyLongTrailingIdx - 2)) - merge(inClose((BodyLongTrailingIdx - 2)), inOpen((BodyLongTrailingIdx -  &
            2)), (inClose((BodyLongTrailingIdx - 2)) >= inOpen((BodyLongTrailingIdx - 2))))) + (merge(inOpen((BodyLongTrailingIdx  &
            - 2)), inClose((BodyLongTrailingIdx - 2)), (inClose((BodyLongTrailingIdx - 2)) >= inOpen((BodyLongTrailingIdx - 2))))  &
            - inLow((BodyLongTrailingIdx - 2)))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)),  &
            (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         ShadowLongPeriodTotal = ShadowLongPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2))  &
            - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i  &
            - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))),  &
            real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose((ShadowLongTrailingIdx - 2)) -  &
            inOpen((ShadowLongTrailingIdx - 2)))), merge((inHigh((ShadowLongTrailingIdx - 2)) - inLow((ShadowLongTrailingIdx -  &
            2))), merge(((inHigh((ShadowLongTrailingIdx - 2)) - merge(inClose((ShadowLongTrailingIdx - 2)),  &
            inOpen((ShadowLongTrailingIdx - 2)), (inClose((ShadowLongTrailingIdx - 2)) >= inOpen((ShadowLongTrailingIdx - 2)))))  &
            + (merge(inOpen((ShadowLongTrailingIdx - 2)), inClose((ShadowLongTrailingIdx - 2)), (inClose((ShadowLongTrailingIdx -  &
            2)) >= inOpen((ShadowLongTrailingIdx - 2)))) - inLow((ShadowLongTrailingIdx - 2)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         ShadowVeryShortPeriodTotalRange0 = merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotalTrailRange0 = merge(abs((inClose(ShadowVeryShortTrailingIdx) -  &
            inOpen(ShadowVeryShortTrailingIdx))), merge((inHigh(ShadowVeryShortTrailingIdx) - inLow(ShadowVeryShortTrailingIdx)),  &
            merge(((inHigh(ShadowVeryShortTrailingIdx) - merge(inClose(ShadowVeryShortTrailingIdx),  &
            inOpen(ShadowVeryShortTrailingIdx), (inClose(ShadowVeryShortTrailingIdx) >= inOpen(ShadowVeryShortTrailingIdx)))) +  &
            (merge(inOpen(ShadowVeryShortTrailingIdx), inClose(ShadowVeryShortTrailingIdx), (inClose(ShadowVeryShortTrailingIdx)  &
            >= inOpen(ShadowVeryShortTrailingIdx))) - inLow(ShadowVeryShortTrailingIdx))), real(0, dp), (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
            TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + (ShadowVeryShortPeriodTotalRange1 -  &
            ShadowVeryShortPeriodTotalTrailRange1)
         ShadowVeryShortPeriodTotal(0) = ShadowVeryShortPeriodTotal(0) + (ShadowVeryShortPeriodTotalRange0 -  &
            ShadowVeryShortPeriodTotalTrailRange0)
         ShadowVeryShortPeriodTotalRange1 = ShadowVeryShortPeriodTotalRange0
         ShadowVeryShortPeriodTotalTrailRange1 = ShadowVeryShortPeriodTotalTrailRange0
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
         ShadowLongTrailingIdx = ShadowLongTrailingIdx + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         BodyShortTrailingIdx = BodyShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyLongPeriodTotal = 0
      BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
      ShadowLongPeriodTotal = 0
      ShadowLongTrailingIdx = startIdx - ShadowLong_avgPeriod
      ShadowVeryShortPeriodTotal(1) = 0
      ShadowVeryShortPeriodTotal(0) = 0
      ShadowVeryShortTrailingIdx = startIdx - ShadowVeryShort_avgPeriod
      BodyShortPeriodTotal = 0
      BodyShortTrailingIdx = startIdx - BodyShort_avgPeriod
      i = BodyLongTrailingIdx
      do while (i < startIdx)
         BodyLongPeriodTotal = BodyLongPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowLongTrailingIdx
      do while (i < startIdx)
         ShadowLongPeriodTotal = ShadowLongPeriodTotal + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2))  &
            - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i  &
            - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))),  &
            real(0, dp), (ShadowLong_rangeType == TA_RangeType_Shadows)), (ShadowLong_rangeType == TA_RangeType_HighLow)),  &
            (ShadowLong_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = ShadowVeryShortTrailingIdx
      do while (i < startIdx)
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))),  &
            merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
            (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(0) = ShadowVeryShortPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) -  &
            inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i),  &
            inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_RealBody))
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
      ShadowVeryShortPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i -  &
         1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
         (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
         (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
         (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
      ShadowVeryShortPeriodTotalTrailRange1 = merge(abs((inClose((ShadowVeryShortTrailingIdx - 1)) -  &
         inOpen((ShadowVeryShortTrailingIdx - 1)))), merge((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
         inLow((ShadowVeryShortTrailingIdx - 1))), merge(((inHigh((ShadowVeryShortTrailingIdx - 1)) -  &
         merge(inClose((ShadowVeryShortTrailingIdx - 1)), inOpen((ShadowVeryShortTrailingIdx - 1)),  &
         (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1))))) +  &
         (merge(inOpen((ShadowVeryShortTrailingIdx - 1)), inClose((ShadowVeryShortTrailingIdx - 1)),  &
         (inClose((ShadowVeryShortTrailingIdx - 1)) >= inOpen((ShadowVeryShortTrailingIdx - 1)))) -  &
         inLow((ShadowVeryShortTrailingIdx - 1)))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
         (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
      do
         if (((merge(1, 0, (.not. (inClose((i - 2)) >= inOpen((i - 2))))) + merge(1, 0, (.not. (inClose((i - 1)) >= inOpen((i -  &
            1)))))) + merge(1, 0, (.not. (inClose(i) >= inOpen(i))))) == 3) then
            outInteger(outIdx) = iand(100, (-merge(1, 0, (((((((((((((abs((inClose((i - 2)) - inOpen((i - 2)))) >  &
               ((BodyLong_factor * merge((BodyLongPeriodTotal / BodyLong_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i -  &
               2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), &
               (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i  &
               - 2)))) - inLow((i - 2)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType ==  &
               TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)), (BodyLong_avgPeriod /= 0.0_dp))) /  &
               merge(2.0_dp, 1.0_dp, (BodyLong_rangeType == TA_RangeType_Shadows)))) .and. ((merge(inOpen((i - 2)), inClose((i -  &
               2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2))) > ((ShadowLong_factor * merge((ShadowLongPeriodTotal  &
               / ShadowLong_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), &
               merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
               (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
               (ShadowLong_rangeType == TA_RangeType_Shadows)), (ShadowLong_rangeType == TA_RangeType_HighLow)),  &
               (ShadowLong_rangeType == TA_RangeType_RealBody)), (ShadowLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
               (ShadowLong_rangeType == TA_RangeType_Shadows))))) .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) <  &
               abs((inClose((i - 2)) - inOpen((i - 2)))))) .and. (inOpen((i - 1)) > inClose((i - 2)))) .and. (inOpen((i - 1)) <=  &
               inHigh((i - 2)))) .and. (inLow((i - 1)) < inClose((i - 2)))) .and. (inLow((i - 1)) >= inLow((i - 2)))) .and.  &
               ((merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1))) >  &
               ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(1) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1))  &
               - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)),  &
               inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
               (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) <  &
               ((BodyShort_factor * merge((BodyShortPeriodTotal / BodyShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
               merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
               (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyShort_rangeType ==  &
               TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType ==  &
               TA_RangeType_RealBody)), (BodyShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyShort_rangeType ==  &
               TA_RangeType_Shadows))))) .and. ((merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i)) <  &
               ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(0) / ShadowVeryShort_avgPeriod),  &
               merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), &
               (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp),  &
               (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_RealBody)), (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp,  &
               1.0_dp, (ShadowVeryShort_rangeType == TA_RangeType_Shadows))))) .and. ((inHigh(i) - merge(inClose(i), inOpen(i),  &
               (inClose(i) >= inOpen(i)))) < ((ShadowVeryShort_factor * merge((ShadowVeryShortPeriodTotal(0) /  &
               ShadowVeryShort_avgPeriod), merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i) -  &
               merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >=  &
               inOpen(i))) - inLow(i))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)),  &
               (ShadowVeryShort_rangeType == TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody)),  &
               (ShadowVeryShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (ShadowVeryShort_rangeType ==  &
               TA_RangeType_Shadows))))) .and. (inLow(i) > inLow((i - 1)))) .and. (inHigh(i) < inHigh((i - 1)))))))
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyLongPeriodTotal = BodyLongPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
            inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
            2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
            dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)),  &
            (BodyLong_rangeType == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - 2)) -  &
            inOpen((BodyLongTrailingIdx - 2)))), merge((inHigh((BodyLongTrailingIdx - 2)) - inLow((BodyLongTrailingIdx - 2))),  &
            merge(((inHigh((BodyLongTrailingIdx - 2)) - merge(inClose((BodyLongTrailingIdx - 2)), inOpen((BodyLongTrailingIdx -  &
            2)), (inClose((BodyLongTrailingIdx - 2)) >= inOpen((BodyLongTrailingIdx - 2))))) + (merge(inOpen((BodyLongTrailingIdx  &
            - 2)), inClose((BodyLongTrailingIdx - 2)), (inClose((BodyLongTrailingIdx - 2)) >= inOpen((BodyLongTrailingIdx - 2))))  &
            - inLow((BodyLongTrailingIdx - 2)))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType  &
            == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)))
         ShadowLongPeriodTotal = ShadowLongPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2))  &
            - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i  &
            - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))),  &
            real(0, dp), (ShadowLong_rangeType == TA_RangeType_Shadows)), (ShadowLong_rangeType == TA_RangeType_HighLow)),  &
            (ShadowLong_rangeType == TA_RangeType_RealBody)) - merge(abs((inClose((ShadowLongTrailingIdx - 2)) -  &
            inOpen((ShadowLongTrailingIdx - 2)))), merge((inHigh((ShadowLongTrailingIdx - 2)) - inLow((ShadowLongTrailingIdx -  &
            2))), merge(((inHigh((ShadowLongTrailingIdx - 2)) - merge(inClose((ShadowLongTrailingIdx - 2)),  &
            inOpen((ShadowLongTrailingIdx - 2)), (inClose((ShadowLongTrailingIdx - 2)) >= inOpen((ShadowLongTrailingIdx - 2)))))  &
            + (merge(inOpen((ShadowLongTrailingIdx - 2)), inClose((ShadowLongTrailingIdx - 2)), (inClose((ShadowLongTrailingIdx -  &
            2)) >= inOpen((ShadowLongTrailingIdx - 2)))) - inLow((ShadowLongTrailingIdx - 2)))), real(0, dp),  &
            (ShadowLong_rangeType == TA_RangeType_Shadows)), (ShadowLong_rangeType == TA_RangeType_HighLow)),  &
            (ShadowLong_rangeType == TA_RangeType_RealBody)))
         ShadowVeryShortPeriodTotalRange0 = merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType ==  &
            TA_RangeType_HighLow)), (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotalTrailRange0 = merge(abs((inClose(ShadowVeryShortTrailingIdx) -  &
            inOpen(ShadowVeryShortTrailingIdx))), merge((inHigh(ShadowVeryShortTrailingIdx) - inLow(ShadowVeryShortTrailingIdx)),  &
            merge(((inHigh(ShadowVeryShortTrailingIdx) - merge(inClose(ShadowVeryShortTrailingIdx),  &
            inOpen(ShadowVeryShortTrailingIdx), (inClose(ShadowVeryShortTrailingIdx) >= inOpen(ShadowVeryShortTrailingIdx)))) +  &
            (merge(inOpen(ShadowVeryShortTrailingIdx), inClose(ShadowVeryShortTrailingIdx), (inClose(ShadowVeryShortTrailingIdx)  &
            >= inOpen(ShadowVeryShortTrailingIdx))) - inLow(ShadowVeryShortTrailingIdx))), real(0, dp),  &
            (ShadowVeryShort_rangeType == TA_RangeType_Shadows)), (ShadowVeryShort_rangeType == TA_RangeType_HighLow)),  &
            (ShadowVeryShort_rangeType == TA_RangeType_RealBody))
         ShadowVeryShortPeriodTotal(1) = ShadowVeryShortPeriodTotal(1) + (ShadowVeryShortPeriodTotalRange1 -  &
            ShadowVeryShortPeriodTotalTrailRange1)
         ShadowVeryShortPeriodTotal(0) = ShadowVeryShortPeriodTotal(0) + (ShadowVeryShortPeriodTotalRange0 -  &
            ShadowVeryShortPeriodTotalTrailRange0)
         ShadowVeryShortPeriodTotalRange1 = ShadowVeryShortPeriodTotalRange0
         ShadowVeryShortPeriodTotalTrailRange1 = ShadowVeryShortPeriodTotalTrailRange0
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
         ShadowLongTrailingIdx = ShadowLongTrailingIdx + 1
         ShadowVeryShortTrailingIdx = ShadowVeryShortTrailingIdx + 1
         BodyShortTrailingIdx = BodyShortTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDL3STARSINSOUTH

end module ta_func_cdl3starsinsouth
