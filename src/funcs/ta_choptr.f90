!> Choppiness Index (True Range Box) (Momentum Indicators): TA-Lib's TA_CHOPTR,
!> translated from its C source (src/ta_func/ta_CHOPTR.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_choptr
use ta_common
use ta_defs
implicit none
private
public :: TA_CHOPTR_Lookback, TA_CHOPTR

contains

integer function TA_CHOPTR_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_CHOPTR_Lookback

integer function TA_CHOPTR(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: today
   integer :: outIdx
   integer :: lookbackTotal
   integer :: i
   real(dp) :: highest
   real(dp) :: lowest
   real(dp) :: sumTR
   real(dp) :: logPeriod
   real(dp) :: tempHT
   real(dp) :: tempLT
   real(dp) :: prevClose
   real(dp) :: trueHigh
   real(dp) :: trueLow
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
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_CHOPTR_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   logPeriod = log10(real(optInTimePeriod, dp))
   outIdx = 0
   today = startIdx
   do while (today <= endIdx)
      highest = inHigh(today)
      lowest = inLow(today)
      sumTR = 0.0_dp
      prevClose = 0.0_dp
      do i = optInTimePeriod, 0, -1
         if (i < optInTimePeriod) then
            tempHT = inHigh((today - i))
            tempLT = inLow((today - i))
            trueHigh = tempHT
            if (prevClose > trueHigh) then
               trueHigh = prevClose
            end if
            trueLow = tempLT
            if (prevClose < trueLow) then
               trueLow = prevClose
            end if
            sumTR = sumTR + (trueHigh - trueLow)
            if (trueHigh > highest) then
               highest = trueHigh
            end if
            if (trueLow < lowest) then
               lowest = trueLow
            end if
         end if
         prevClose = inClose((today - i))
      end do
      if (sumTR <= 0.0_dp) then
         outReal(outIdx) = 100.0_dp
      else
         outReal(outIdx) = 100.0_dp * (log10((sumTR / (highest - lowest))) / logPeriod)
      end if
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CHOPTR

end module ta_func_choptr
