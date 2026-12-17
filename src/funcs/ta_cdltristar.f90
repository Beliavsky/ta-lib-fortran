!> Tristar Pattern (Pattern Recognition): TA-Lib's TA_CDLTRISTAR,
!> translated from its C source (src/ta_func/ta_CDLTRISTAR.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cdltristar
use ta_common
use ta_defs
implicit none
private
public :: TA_CDLTRISTAR_Lookback, TA_CDLTRISTAR

contains

integer function TA_CDLTRISTAR_Lookback() result(ta_ret)
   integer :: BodyDoji_avgPeriod
   ta_ret = 0
   BodyDoji_avgPeriod = TA_Globals%candleSettings(TA_BodyDoji)%avgPeriod
   ta_ret = BodyDoji_avgPeriod + 2
   return
end function TA_CDLTRISTAR_Lookback

integer function TA_CDLTRISTAR(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outInteger)  &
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
   real(dp) :: BodyPeriodTotal
   integer :: i
   integer :: outIdx
   integer :: BodyTrailingIdx
   integer :: lookbackTotal
   integer :: BodyDoji_rangeType
   integer :: BodyDoji_avgPeriod
   real(dp) :: BodyDoji_factor
   ta_ret = 0
   BodyDoji_rangeType = TA_Globals%candleSettings(TA_BodyDoji)%rangeType
   BodyDoji_avgPeriod = TA_Globals%candleSettings(TA_BodyDoji)%avgPeriod
   BodyDoji_factor = TA_Globals%candleSettings(TA_BodyDoji)%factor
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   lookbackTotal = TA_CDLTRISTAR_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (BodyDoji_rangeType == TA_RangeType_RealBody) then
      BodyPeriodTotal = 0
      BodyTrailingIdx = (startIdx - 2) - BodyDoji_avgPeriod
      i = BodyTrailingIdx
      do while (i < (startIdx - 2))
         BodyPeriodTotal = BodyPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((abs((inClose((i - 2)) - inOpen((i - 2)))) <= ((BodyDoji_factor * merge((BodyPeriodTotal / BodyDoji_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)), (TA_RangeType_RealBody ==  &
            TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_RealBody ==  &
            TA_RangeType_Shadows)))) .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) <= ((BodyDoji_factor *  &
            merge((BodyPeriodTotal / BodyDoji_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2))  &
            - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i  &
            - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))),  &
            real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) <= ((BodyDoji_factor *  &
            merge((BodyPeriodTotal / BodyDoji_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2))  &
            - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i  &
            - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))),  &
            real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows))))) then
            outInteger(outIdx) = 0
            if ((merge(1, 0, (merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) < inClose((i - 1)))) > merge(inOpen((i -  &
               2)), inClose((i - 2)), (inOpen((i - 2)) > inClose((i - 2)))))) /= 0) .and. (merge(inOpen(i), inClose(i),  &
               (inOpen(i) > inClose(i))) < merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) > inClose((i - 1)))))) then
               outInteger(outIdx) = -100
            end if
            if ((merge(1, 0, (merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) > inClose((i - 1)))) < merge(inOpen((i -  &
               2)), inClose((i - 2)), (inOpen((i - 2)) < inClose((i - 2)))))) /= 0) .and. (merge(inOpen(i), inClose(i),  &
               (inOpen(i) < inClose(i))) > merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) < inClose((i - 1)))))) then
               outInteger(outIdx) = 100
            end if
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyPeriodTotal = BodyPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody == TA_RangeType_HighLow)),  &
            (TA_RangeType_RealBody == TA_RangeType_RealBody)) - merge(abs((inClose(BodyTrailingIdx) - inOpen(BodyTrailingIdx))),  &
            merge((inHigh(BodyTrailingIdx) - inLow(BodyTrailingIdx)), merge(((inHigh(BodyTrailingIdx) -  &
            merge(inClose(BodyTrailingIdx), inOpen(BodyTrailingIdx), (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx)))) +  &
            (merge(inOpen(BodyTrailingIdx), inClose(BodyTrailingIdx), (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx))) -  &
            inLow(BodyTrailingIdx))), real(0, dp), (TA_RangeType_RealBody == TA_RangeType_Shadows)), (TA_RangeType_RealBody ==  &
            TA_RangeType_HighLow)), (TA_RangeType_RealBody == TA_RangeType_RealBody)))
         i = i + 1
         BodyTrailingIdx = BodyTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (BodyDoji_rangeType == TA_RangeType_HighLow) then
      BodyPeriodTotal = 0
      BodyTrailingIdx = (startIdx - 2) - BodyDoji_avgPeriod
      i = BodyTrailingIdx
      do while (i < (startIdx - 2))
         BodyPeriodTotal = BodyPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((abs((inClose((i - 2)) - inOpen((i - 2)))) <= ((BodyDoji_factor * merge((BodyPeriodTotal / BodyDoji_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)), (TA_RangeType_HighLow ==  &
            TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_HighLow ==  &
            TA_RangeType_Shadows)))) .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) <= ((BodyDoji_factor *  &
            merge((BodyPeriodTotal / BodyDoji_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2))  &
            - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i  &
            - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))),  &
            real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) <= ((BodyDoji_factor *  &
            merge((BodyPeriodTotal / BodyDoji_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2))  &
            - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i  &
            - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))),  &
            real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows))))) then
            outInteger(outIdx) = 0
            if ((merge(1, 0, (merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) < inClose((i - 1)))) > merge(inOpen((i -  &
               2)), inClose((i - 2)), (inOpen((i - 2)) > inClose((i - 2)))))) /= 0) .and. (merge(inOpen(i), inClose(i),  &
               (inOpen(i) > inClose(i))) < merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) > inClose((i - 1)))))) then
               outInteger(outIdx) = -100
            end if
            if ((merge(1, 0, (merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) > inClose((i - 1)))) < merge(inOpen((i -  &
               2)), inClose((i - 2)), (inOpen((i - 2)) < inClose((i - 2)))))) /= 0) .and. (merge(inOpen(i), inClose(i),  &
               (inOpen(i) < inClose(i))) > merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) < inClose((i - 1)))))) then
               outInteger(outIdx) = 100
            end if
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyPeriodTotal = BodyPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow == TA_RangeType_HighLow)),  &
            (TA_RangeType_HighLow == TA_RangeType_RealBody)) - merge(abs((inClose(BodyTrailingIdx) - inOpen(BodyTrailingIdx))),  &
            merge((inHigh(BodyTrailingIdx) - inLow(BodyTrailingIdx)), merge(((inHigh(BodyTrailingIdx) -  &
            merge(inClose(BodyTrailingIdx), inOpen(BodyTrailingIdx), (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx)))) +  &
            (merge(inOpen(BodyTrailingIdx), inClose(BodyTrailingIdx), (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx))) -  &
            inLow(BodyTrailingIdx))), real(0, dp), (TA_RangeType_HighLow == TA_RangeType_Shadows)), (TA_RangeType_HighLow ==  &
            TA_RangeType_HighLow)), (TA_RangeType_HighLow == TA_RangeType_RealBody)))
         i = i + 1
         BodyTrailingIdx = BodyTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else if (BodyDoji_rangeType == TA_RangeType_Shadows) then
      BodyPeriodTotal = 0
      BodyTrailingIdx = (startIdx - 2) - BodyDoji_avgPeriod
      i = BodyTrailingIdx
      do while (i < (startIdx - 2))
         BodyPeriodTotal = BodyPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
            TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((abs((inClose((i - 2)) - inOpen((i - 2)))) <= ((BodyDoji_factor * merge((BodyPeriodTotal / BodyDoji_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (TA_RangeType_Shadows ==  &
            TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)), (TA_RangeType_Shadows ==  &
            TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (TA_RangeType_Shadows ==  &
            TA_RangeType_Shadows)))) .and. (abs((inClose((i - 1)) - inOpen((i - 1)))) <= ((BodyDoji_factor *  &
            merge((BodyPeriodTotal / BodyDoji_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2))  &
            - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i  &
            - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))),  &
            real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows))))) .and. (abs((inClose(i) - inOpen(i))) <= ((BodyDoji_factor *  &
            merge((BodyPeriodTotal / BodyDoji_avgPeriod), merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2))  &
            - inLow((i - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i  &
            - 2))))) + (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))),  &
            real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody)), (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp,  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows))))) then
            outInteger(outIdx) = 0
            if ((merge(1, 0, (merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) < inClose((i - 1)))) > merge(inOpen((i -  &
               2)), inClose((i - 2)), (inOpen((i - 2)) > inClose((i - 2)))))) /= 0) .and. (merge(inOpen(i), inClose(i),  &
               (inOpen(i) > inClose(i))) < merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) > inClose((i - 1)))))) then
               outInteger(outIdx) = -100
            end if
            if ((merge(1, 0, (merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) > inClose((i - 1)))) < merge(inOpen((i -  &
               2)), inClose((i - 2)), (inOpen((i - 2)) < inClose((i - 2)))))) /= 0) .and. (merge(inOpen(i), inClose(i),  &
               (inOpen(i) < inClose(i))) > merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) < inClose((i - 1)))))) then
               outInteger(outIdx) = 100
            end if
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyPeriodTotal = BodyPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows == TA_RangeType_HighLow)),  &
            (TA_RangeType_Shadows == TA_RangeType_RealBody)) - merge(abs((inClose(BodyTrailingIdx) - inOpen(BodyTrailingIdx))),  &
            merge((inHigh(BodyTrailingIdx) - inLow(BodyTrailingIdx)), merge(((inHigh(BodyTrailingIdx) -  &
            merge(inClose(BodyTrailingIdx), inOpen(BodyTrailingIdx), (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx)))) +  &
            (merge(inOpen(BodyTrailingIdx), inClose(BodyTrailingIdx), (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx))) -  &
            inLow(BodyTrailingIdx))), real(0, dp), (TA_RangeType_Shadows == TA_RangeType_Shadows)), (TA_RangeType_Shadows ==  &
            TA_RangeType_HighLow)), (TA_RangeType_Shadows == TA_RangeType_RealBody)))
         i = i + 1
         BodyTrailingIdx = BodyTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   else
      BodyPeriodTotal = 0
      BodyTrailingIdx = (startIdx - 2) - BodyDoji_avgPeriod
      i = BodyTrailingIdx
      do while (i < (startIdx - 2))
         BodyPeriodTotal = BodyPeriodTotal + merge(abs((inClose(i) - inOpen(i))), merge((inHigh(i) - inLow(i)), merge(((inHigh(i)  &
            - merge(inClose(i), inOpen(i), (inClose(i) >= inOpen(i)))) + (merge(inOpen(i), inClose(i), (inClose(i) >= inOpen(i)))  &
            - inLow(i))), real(0, dp), (BodyDoji_rangeType == TA_RangeType_Shadows)), (BodyDoji_rangeType ==  &
            TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody))
         i = i + 1
      end do
      i = startIdx
      outIdx = 0
      do
         if (((abs((inClose((i - 2)) - inOpen((i - 2)))) <= ((BodyDoji_factor * merge((BodyPeriodTotal / BodyDoji_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (BodyDoji_rangeType ==  &
            TA_RangeType_Shadows)), (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody)), &
            (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyDoji_rangeType == TA_RangeType_Shadows)))) .and.  &
            (abs((inClose((i - 1)) - inOpen((i - 1)))) <= ((BodyDoji_factor * merge((BodyPeriodTotal / BodyDoji_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (BodyDoji_rangeType ==  &
            TA_RangeType_Shadows)), (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody)), &
            (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyDoji_rangeType == TA_RangeType_Shadows))))) .and.  &
            (abs((inClose(i) - inOpen(i))) <= ((BodyDoji_factor * merge((BodyPeriodTotal / BodyDoji_avgPeriod),  &
            merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i - 2))), merge(((inHigh((i - 2)) -  &
            merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) + (merge(inOpen((i - 2)), inClose((i  &
            - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp), (BodyDoji_rangeType ==  &
            TA_RangeType_Shadows)), (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody)), &
            (BodyDoji_avgPeriod /= 0.0_dp))) / merge(2.0_dp, 1.0_dp, (BodyDoji_rangeType == TA_RangeType_Shadows))))) then
            outInteger(outIdx) = 0
            if ((merge(1, 0, (merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) < inClose((i - 1)))) > merge(inOpen((i -  &
               2)), inClose((i - 2)), (inOpen((i - 2)) > inClose((i - 2)))))) /= 0) .and. (merge(inOpen(i), inClose(i),  &
               (inOpen(i) > inClose(i))) < merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) > inClose((i - 1)))))) then
               outInteger(outIdx) = -100
            end if
            if ((merge(1, 0, (merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) > inClose((i - 1)))) < merge(inOpen((i -  &
               2)), inClose((i - 2)), (inOpen((i - 2)) < inClose((i - 2)))))) /= 0) .and. (merge(inOpen(i), inClose(i),  &
               (inOpen(i) < inClose(i))) > merge(inOpen((i - 1)), inClose((i - 1)), (inOpen((i - 1)) < inClose((i - 1)))))) then
               outInteger(outIdx) = 100
            end if
            outIdx = outIdx + 1
         else
            outInteger(outIdx) = 0
            outIdx = outIdx + 1
         end if
         BodyPeriodTotal = BodyPeriodTotal + (merge(abs((inClose((i - 2)) - inOpen((i - 2)))), merge((inHigh((i - 2)) - inLow((i  &
            - 2))), merge(((inHigh((i - 2)) - merge(inClose((i - 2)), inOpen((i - 2)), (inClose((i - 2)) >= inOpen((i - 2))))) +  &
            (merge(inOpen((i - 2)), inClose((i - 2)), (inClose((i - 2)) >= inOpen((i - 2)))) - inLow((i - 2)))), real(0, dp),  &
            (BodyDoji_rangeType == TA_RangeType_Shadows)), (BodyDoji_rangeType == TA_RangeType_HighLow)), (BodyDoji_rangeType ==  &
            TA_RangeType_RealBody)) - merge(abs((inClose(BodyTrailingIdx) - inOpen(BodyTrailingIdx))),  &
            merge((inHigh(BodyTrailingIdx) - inLow(BodyTrailingIdx)), merge(((inHigh(BodyTrailingIdx) -  &
            merge(inClose(BodyTrailingIdx), inOpen(BodyTrailingIdx), (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx)))) +  &
            (merge(inOpen(BodyTrailingIdx), inClose(BodyTrailingIdx), (inClose(BodyTrailingIdx) >= inOpen(BodyTrailingIdx))) -  &
            inLow(BodyTrailingIdx))), real(0, dp), (BodyDoji_rangeType == TA_RangeType_Shadows)), (BodyDoji_rangeType ==  &
            TA_RangeType_HighLow)), (BodyDoji_rangeType == TA_RangeType_RealBody)))
         i = i + 1
         BodyTrailingIdx = BodyTrailingIdx + 1
         if (.not. (i <= endIdx)) exit
      end do
      outNBElement = outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
end function TA_CDLTRISTAR

end module ta_func_cdltristar
