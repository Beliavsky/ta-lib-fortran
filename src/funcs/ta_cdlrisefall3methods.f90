!> Rising/Falling Three Methods (Pattern Recognition): TA-Lib's TA_CDLRISEFALL3METHODS,
!> translated from its C source (src/ta_func/ta_CDLRISEFALL3METHODS.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdlrisefall3methods
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLRISEFALL3METHODS_Lookback, TA_CDLRISEFALL3METHODS

contains

integer function TA_CDLRISEFALL3METHODS_Lookback() result(ta_ret)
   integer :: BodyLong_avgPeriod
   integer :: BodyShort_avgPeriod
   ta_ret = 0
   BodyLong_avgPeriod = TA_Globals%candleSettings(TA_BodyLong)%avgPeriod
   BodyShort_avgPeriod = TA_Globals%candleSettings(TA_BodyShort)%avgPeriod
   ta_ret = merge(BodyShort_avgPeriod, BodyLong_avgPeriod, (BodyShort_avgPeriod > BodyLong_avgPeriod)) + 4
   return
end function TA_CDLRISEFALL3METHODS_Lookback

integer function TA_CDLRISEFALL3METHODS(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: BodyPeriodTotal(0:5 - 1)
   real(dp) :: BodyPeriodTotalRange1
   real(dp) :: BodyPeriodTotalTrailRange1
   real(dp) :: BodyPeriodTotalRange2
   real(dp) :: BodyPeriodTotalTrailRange2
   real(dp) :: BodyPeriodTotalRange3
   real(dp) :: BodyPeriodTotalTrailRange3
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
   lookbackTotal = TA_CDLRISEFALL3METHODS_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   BodyPeriodTotal(4) = 0
   BodyPeriodTotal(3) = 0
   BodyPeriodTotal(2) = 0
   BodyPeriodTotal(1) = 0
   BodyPeriodTotal(0) = 0
   BodyShortTrailingIdx = startIdx - BodyShort_avgPeriod
   BodyLongTrailingIdx = startIdx - BodyLong_avgPeriod
   i = BodyShortTrailingIdx
   do while (i < startIdx)
      BodyPeriodTotal(3) = BodyPeriodTotal(3) + merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) -  &
         inLow((i - 3))), merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i -  &
         3))))) + (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0,  &
         dp), (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)),  &
         (BodyShort_rangeType == TA_RangeType_RealBody))
      BodyPeriodTotal(2) = BodyPeriodTotal(2) + merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) -  &
         inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i -  &
         2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0,  &
         dp), (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)),  &
         (BodyShort_rangeType == TA_RangeType_RealBody))
      BodyPeriodTotal(1) = BodyPeriodTotal(1) + merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) -  &
         inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
         1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0,  &
         dp), (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)),  &
         (BodyShort_rangeType == TA_RangeType_RealBody))
      i = i + 1
   end do
   i = BodyLongTrailingIdx
   do while (i < startIdx)
      BodyPeriodTotal(4) = BodyPeriodTotal(4) + merge(abs((inClose((i - 4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) -  &
         inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i - 4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i -  &
         4))))) + (merge(inOpen((i - 4)), inClose((i - 4)), (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0,  &
         dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType  &
         == TA_RangeType_RealBody))
      BodyPeriodTotal(0) = BodyPeriodTotal(0) + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
         merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i)  &
         >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType ==  &
         TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody))
      i = i + 1
   end do
   i = startIdx
   outIdx = 0
   BodyPeriodTotalRange2 = merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))),  &
      merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
      (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
      (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType ==  &
      TA_RangeType_RealBody))
   BodyPeriodTotalTrailRange2 = merge(abs((inClose((BodyShortTrailingIdx - 2)) - inOpen((BodyShortTrailingIdx - 2)))),  &
      merge((inHigh((BodyShortTrailingIdx - 2)) - inLow((BodyShortTrailingIdx - 2))), merge(((inHigh((BodyShortTrailingIdx - 2))  &
      - merge(inClose((BodyShortTrailingIdx - 2)), inOpen((BodyShortTrailingIdx - 2)), (inClose((BodyShortTrailingIdx - 2)) >=  &
      inOpen((BodyShortTrailingIdx - 2))))) + (merge(inOpen((BodyShortTrailingIdx - 2)), inClose((BodyShortTrailingIdx - 2)),  &
      (inClose((BodyShortTrailingIdx - 2)) >= inOpen((BodyShortTrailingIdx - 2)))) - inLow((BodyShortTrailingIdx - 2)))), real(0,  &
      dp), (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType  &
      == TA_RangeType_RealBody))
   BodyPeriodTotalRange3 = merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) - inLow((i - 3))),  &
      merge(((inHigh((i - 3)) - merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) +  &
      (merge(inOpen((i - 3)), inClose((i - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0, dp),  &
      (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType ==  &
      TA_RangeType_RealBody))
   BodyPeriodTotalTrailRange3 = merge(abs((inClose((BodyShortTrailingIdx - 3)) - inOpen((BodyShortTrailingIdx - 3)))),  &
      merge((inHigh((BodyShortTrailingIdx - 3)) - inLow((BodyShortTrailingIdx - 3))), merge(((inHigh((BodyShortTrailingIdx - 3))  &
      - merge(inClose((BodyShortTrailingIdx - 3)), inOpen((BodyShortTrailingIdx - 3)), (inClose((BodyShortTrailingIdx - 3)) >=  &
      inOpen((BodyShortTrailingIdx - 3))))) + (merge(inOpen((BodyShortTrailingIdx - 3)), inClose((BodyShortTrailingIdx - 3)),  &
      (inClose((BodyShortTrailingIdx - 3)) >= inOpen((BodyShortTrailingIdx - 3)))) - inLow((BodyShortTrailingIdx - 3)))), real(0,  &
      dp), (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType  &
      == TA_RangeType_RealBody))
   do
      if (((merge(1, 0, (merge(1, 0, (inClose((i - 4)) >= inOpen((i - 4)))) /= merge(1, 0, (inClose((i - 3)) >= inOpen((i -  &
         3)))))) + merge(1, 0, (merge(1, 0, (inClose((i - 3)) >= inOpen((i - 3)))) == merge(1, 0, (inClose((i - 2)) >= inOpen((i  &
         - 2))))))) + merge(1, 0, (merge(1, 0, (inClose((i - 2)) >= inOpen((i - 2)))) == merge(1, 0, (inClose((i - 1)) >=  &
         inOpen((i - 1))))))) == 3) then
         outInteger(outIdx) = iand((100 * merge(1, (-1), (inClose((i - 4)) >= inOpen((i - 4))))), (-merge(1, 0,  &
            ((((((((((((((((merge(1, 0, (inClose((i - 1)) >= inOpen((i - 1)))) /= merge(1, 0, (inClose(i) >= inOpen(i)))) .and.  &
            ((inOpen((i - 3)) < inHigh((i - 4))) .or. (inClose((i - 3)) < inHigh((i - 4))))) .and. ((inOpen((i - 3)) > inLow((i -  &
            4))) .or. (inClose((i - 3)) > inLow((i - 4))))) .and. ((inOpen((i - 2)) < inHigh((i - 4))) .or. (inClose((i - 2)) <  &
            inHigh((i - 4))))) .and. ((inOpen((i - 2)) > inLow((i - 4))) .or. (inClose((i - 2)) > inLow((i - 4))))) .and.  &
            ((inOpen((i - 1)) < inHigh((i - 4))) .or. (inClose((i - 1)) < inHigh((i - 4))))) .and. ((inOpen((i - 1)) > inLow((i -  &
            4))) .or. (inClose((i - 1)) > inLow((i - 4))))) .and. (((inClose((i - 4)) >= inOpen((i - 4))) .and. (inClose((i - 2))  &
            < inClose((i - 3)))) .or. ((.not. (inClose((i - 4)) >= inOpen((i - 4)))) .and. (inClose((i - 3)) < inClose((i -  &
            2)))))) .and. (((inClose((i - 4)) >= inOpen((i - 4))) .and. (inClose((i - 1)) < inClose((i - 2)))) .or. ((.not.  &
            (inClose((i - 4)) >= inOpen((i - 4)))) .and. (inClose((i - 2)) < inClose((i - 1)))))) .and. (((inClose((i - 4)) >=  &
            inOpen((i - 4))) .and. (inOpen(i) > inClose((i - 1)))) .or. ((.not. (inClose((i - 4)) >= inOpen((i - 4)))) .and.  &
            (inClose((i - 1)) > inOpen(i))))) .and. (((inClose((i - 4)) >= inOpen((i - 4))) .and. (inClose(i) > inClose((i -  &
            4)))) .or. ((.not. (inClose((i - 4)) >= inOpen((i - 4)))) .and. (inClose((i - 4)) > inClose(i))))) .and.  &
            (abs((inClose((i - 4)) - inOpen((i - 4)))) > ((BodyLong_factor * merge((BodyPeriodTotal(4) / BodyLong_avgPeriod),  &
            merge(abs((inClose((i - 4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) - inLow((i - 4))), merge(((inHigh((i - 4)) -  &
            merge(inClose((i - 4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i - 4))))) + (merge(inOpen((i - 4)), inClose((i  &
            - 4)), (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0, dp), (BodyLong_rangeType ==  &
            TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)), &
            (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType == TA_RangeType_Shadows))))) .and.  &
            (abs((inClose((i - 3)) - inOpen((i - 3)))) < ((BodyShort_factor * merge((BodyPeriodTotal(3) / BodyShort_avgPeriod),  &
            merge(abs((inClose((i - 3)) - inOpen((i - 3)))), merge((inHigh((i - 3)) - inLow((i - 3))), merge(((inHigh((i - 3)) -  &
            merge(inClose((i - 3)), inOpen((i - 3)), (inClose((i - 3)) >= inOpen((i - 3))))) + (merge(inOpen((i - 3)), inClose((i  &
            - 3)), (inClose((i - 3)) >= inOpen((i - 3)))) - inLow((i - 3)))), real(0, dp), (BodyShort_rangeType ==  &
            TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType ==  &
            TA_RangeType_RealBody)), (BodyShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyShort_rangeType ==  &
            TA_RangeType_Shadows))))) .and. (abs((inClose((i - 2)) - inOpen((i - 2)))) < ((BodyShort_factor *  &
            merge((BodyPeriodTotal(2) / BodyShort_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i -  &
            2)) - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >=  &
            inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i -  &
            2)))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)),  &
            (BodyShort_rangeType == TA_RangeType_RealBody)), (BodyShort_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (BodyShort_rangeType == TA_RangeType_Shadows))))) .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) <  &
            ((BodyShort_factor * merge((BodyPeriodTotal(1) / BodyShort_avgPeriod), merge(abs((inClose((i - 1)) - inOpen((i -  &
            1)))), merge((inHigh((i - 1)) - inLow((i - 1))), merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)),  &
            (inClose((i - 1)) >= inOpen((i - 1))))) + (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i -  &
            1)))) - inLow((i - 1)))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType ==  &
            TA_RangeType_HighLow)), (BodyShort_rangeType == TA_RangeType_RealBody)), (BodyShort_avgPeriod /= 0.0_dp))) /  &
            merge(2.0_dp, 1.0_dp, (BodyShort_rangeType == TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) >  &
            ((BodyLong_factor * merge((BodyPeriodTotal(0) / BodyLong_avgPeriod), merge(abs((inClose(i) - inOpen(i))),  &
            merge((inHigh(i) - inLow(i)), merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) +  &
            (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType ==  &
            TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)), &
            (BodyLong_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyLong_rangeType == TA_RangeType_Shadows))))))))
         outIdx = outIdx + 1
      else
         outInteger(outIdx) = 0
         outIdx = outIdx + 1
      end if
      BodyPeriodTotal(4) = BodyPeriodTotal(4) + (merge(abs((inClose((i - 4)) - inOpen((i - 4)))), merge((inHigh((i - 4)) -  &
         inLow((i - 4))), merge(((inHigh((i - 4)) - merge(inClose((i - 4)), inOpen((i - 4)), (inClose((i - 4)) >= inOpen((i -  &
         4))))) + (merge(inOpen((i - 4)), inClose((i - 4)), (inClose((i - 4)) >= inOpen((i - 4)))) - inLow((i - 4)))), real(0,  &
         dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType  &
         == TA_RangeType_RealBody)) - merge(abs((inClose((BodyLongTrailingIdx - 4)) - inOpen((BodyLongTrailingIdx - 4)))),  &
         merge((inHigh((BodyLongTrailingIdx - 4)) - inLow((BodyLongTrailingIdx - 4))), merge(((inHigh((BodyLongTrailingIdx - 4))  &
         - merge(inClose((BodyLongTrailingIdx - 4)), inOpen((BodyLongTrailingIdx - 4)), (inClose((BodyLongTrailingIdx - 4)) >=  &
         inOpen((BodyLongTrailingIdx - 4))))) + (merge(inOpen((BodyLongTrailingIdx - 4)), inClose((BodyLongTrailingIdx - 4)),  &
         (inClose((BodyLongTrailingIdx - 4)) >= inOpen((BodyLongTrailingIdx - 4)))) - inLow((BodyLongTrailingIdx - 4)))), real(0,  &
         dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType == TA_RangeType_HighLow)), (BodyLong_rangeType  &
         == TA_RangeType_RealBody)))
      BodyPeriodTotalRange1 = merge(abs((inClose((i - 1)) - inOpen((i - 1)))), merge((inHigh((i - 1)) - inLow((i - 1))),  &
         merge(((inHigh((i - 1)) - merge(inClose((i - 1)), inOpen((i - 1)), (inClose((i - 1)) >= inOpen((i - 1))))) +  &
         (merge(inOpen((i - 1)), inClose((i - 1)), (inClose((i - 1)) >= inOpen((i - 1)))) - inLow((i - 1)))), real(0, dp),  &
         (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)), (BodyShort_rangeType ==  &
         TA_RangeType_RealBody))
      BodyPeriodTotalTrailRange1 = merge(abs((inClose((BodyShortTrailingIdx - 1)) - inOpen((BodyShortTrailingIdx - 1)))),  &
         merge((inHigh((BodyShortTrailingIdx - 1)) - inLow((BodyShortTrailingIdx - 1))), merge(((inHigh((BodyShortTrailingIdx -  &
         1)) - merge(inClose((BodyShortTrailingIdx - 1)), inOpen((BodyShortTrailingIdx - 1)), (inClose((BodyShortTrailingIdx -  &
         1)) >= inOpen((BodyShortTrailingIdx - 1))))) + (merge(inOpen((BodyShortTrailingIdx - 1)), inClose((BodyShortTrailingIdx  &
         - 1)), (inClose((BodyShortTrailingIdx - 1)) >= inOpen((BodyShortTrailingIdx - 1)))) - inLow((BodyShortTrailingIdx -  &
         1)))), real(0, dp), (BodyShort_rangeType == TA_RangeType_Shadows)), (BodyShort_rangeType == TA_RangeType_HighLow)),  &
         (BodyShort_rangeType == TA_RangeType_RealBody))
      BodyPeriodTotal(3) = BodyPeriodTotal(3) + (BodyPeriodTotalRange3 - BodyPeriodTotalTrailRange3)
      BodyPeriodTotal(2) = BodyPeriodTotal(2) + (BodyPeriodTotalRange2 - BodyPeriodTotalTrailRange2)
      BodyPeriodTotal(1) = BodyPeriodTotal(1) + (BodyPeriodTotalRange1 - BodyPeriodTotalTrailRange1)
      BodyPeriodTotalRange3 = BodyPeriodTotalRange2
      BodyPeriodTotalTrailRange3 = BodyPeriodTotalTrailRange2
      BodyPeriodTotalRange2 = BodyPeriodTotalRange1
      BodyPeriodTotalTrailRange2 = BodyPeriodTotalTrailRange1
      BodyPeriodTotal(0) = BodyPeriodTotal(0) + (merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)),  &
         merge(((inHigh(i) - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i)  &
         >= inOpen(i))) - inLow(i))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType ==  &
         TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)) - merge(abs((inClose(BodyLongTrailingIdx) -  &
         inOpen(BodyLongTrailingIdx))), merge((inHigh(BodyLongTrailingIdx) - inLow(BodyLongTrailingIdx)),  &
         merge(((inHigh(BodyLongTrailingIdx) - merge(inClose(BodyLongTrailingIdx), inOpen(BodyLongTrailingIdx),  &
         (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx)))) + (merge(inOpen(BodyLongTrailingIdx),  &
         inClose(BodyLongTrailingIdx), (inClose(BodyLongTrailingIdx) >= inOpen(BodyLongTrailingIdx))) -  &
         inLow(BodyLongTrailingIdx))), real(0, dp), (BodyLong_rangeType == TA_RangeType_Shadows)), (BodyLong_rangeType ==  &
         TA_RangeType_HighLow)), (BodyLong_rangeType == TA_RangeType_RealBody)))
      i = i + 1
      BodyShortTrailingIdx = BodyShortTrailingIdx + 1
      BodyLongTrailingIdx = BodyLongTrailingIdx + 1
      if (.not. (i <= endIdx)) exit
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CDLRISEFALL3METHODS

end module ta_func_cdlrisefall3methods
