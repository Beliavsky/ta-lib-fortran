!> Acceleration Bands (Overlap Studies): TA-Lib's TA_ACCBANDS,
!> translated from its C source (src/ta_func/ta_ACCBANDS.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_accbands
use ta_common
use ta_defs
use ta_func_sma
implicit none
private
public :: TA_ACCBANDS_Lookback, TA_ACCBANDS

contains

integer function TA_ACCBANDS_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_SMA_Lookback(optInTimePeriod)
   return
end function TA_ACCBANDS_Lookback

integer function TA_ACCBANDS(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, outBegIdx, outNBElement, outRealUpperBand, &
   outRealMiddleBand, outRealLowerBand) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outRealUpperBand(0:)
   real(dp), intent(inout) :: outRealMiddleBand(0:)
   real(dp), intent(inout) :: outRealLowerBand(0:)
   real(dp) :: periodTotalUpper
   real(dp) :: periodTotalMiddle
   real(dp) :: periodTotalLower
   real(dp) :: tempUpper
   real(dp) :: tempMiddle
   real(dp) :: tempLower
   real(dp) :: tempReal
   integer :: i
   integer :: outIdx
   integer :: trailingIdx
   integer :: lookbackTotal
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_SMA_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   periodTotalUpper = 0.0_dp
   periodTotalMiddle = 0.0_dp
   periodTotalLower = 0.0_dp
   trailingIdx = startIdx - lookbackTotal
   i = trailingIdx
   do while (i < startIdx)
      tempReal = inHigh(i) + inLow(i)
      if (.not. (abs(tempReal) <= (0.00000000000001_dp * (abs(inHigh(i)) + abs(inLow(i)))))) then
         tempReal = (4 * (inHigh(i) - inLow(i))) / tempReal
         periodTotalUpper = periodTotalUpper + (inHigh(i) * (1 + tempReal))
         periodTotalLower = periodTotalLower + (inLow(i) * (1 - tempReal))
      else
         periodTotalUpper = periodTotalUpper + inHigh(i)
         periodTotalLower = periodTotalLower + inLow(i)
      end if
      periodTotalMiddle = periodTotalMiddle + inClose(i)
      i = i + 1
   end do
   outIdx = 0
   do while (i <= endIdx)
      tempReal = inHigh(i) + inLow(i)
      if (.not. (abs(tempReal) <= (0.00000000000001_dp * (abs(inHigh(i)) + abs(inLow(i)))))) then
         tempReal = (4 * (inHigh(i) - inLow(i))) / tempReal
         periodTotalUpper = periodTotalUpper + (inHigh(i) * (1 + tempReal))
         periodTotalLower = periodTotalLower + (inLow(i) * (1 - tempReal))
      else
         periodTotalUpper = periodTotalUpper + inHigh(i)
         periodTotalLower = periodTotalLower + inLow(i)
      end if
      periodTotalMiddle = periodTotalMiddle + inClose(i)
      i = i + 1
      tempUpper = periodTotalUpper
      tempMiddle = periodTotalMiddle
      tempLower = periodTotalLower
      tempReal = inHigh(trailingIdx) + inLow(trailingIdx)
      if (.not. (abs(tempReal) <= (0.00000000000001_dp * (abs(inHigh(trailingIdx)) + abs(inLow(trailingIdx)))))) then
         tempReal = (4 * (inHigh(trailingIdx) - inLow(trailingIdx))) / tempReal
         periodTotalUpper = periodTotalUpper - (inHigh(trailingIdx) * (1 + tempReal))
         periodTotalLower = periodTotalLower - (inLow(trailingIdx) * (1 - tempReal))
      else
         periodTotalUpper = periodTotalUpper - inHigh(trailingIdx)
         periodTotalLower = periodTotalLower - inLow(trailingIdx)
      end if
      periodTotalMiddle = periodTotalMiddle - inClose(trailingIdx)
      trailingIdx = trailingIdx + 1
      outRealUpperBand(outIdx) = tempUpper / real(optInTimePeriod, dp)
      outRealMiddleBand(outIdx) = tempMiddle / real(optInTimePeriod, dp)
      outRealLowerBand(outIdx) = tempLower / real(optInTimePeriod, dp)
      outIdx = outIdx + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_ACCBANDS

end module ta_func_accbands
