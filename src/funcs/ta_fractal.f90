!> Williams Fractal (Momentum Indicators): TA-Lib's TA_FRACTAL,
!> translated from its C source (src/ta_func/ta_FRACTAL.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_fractal
use ta_common
use ta_defs
implicit none
private
public :: TA_FRACTAL_Lookback, TA_FRACTAL

contains

integer function TA_FRACTAL_Lookback(optInLeftBars, optInRightBars) result(ta_ret)
   integer, value :: optInLeftBars
   integer, value :: optInRightBars
   ta_ret = 0
   if (optInLeftBars == TA_INTEGER_DEFAULT) then
      optInLeftBars = 2
   else if ((optInLeftBars < 1) .or. (optInLeftBars > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInRightBars == TA_INTEGER_DEFAULT) then
      optInRightBars = 2
   else if ((optInRightBars < 1) .or. (optInRightBars > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInLeftBars + optInRightBars
   return
end function TA_FRACTAL_Lookback

integer function TA_FRACTAL(startIdx, endIdx, inHigh, inLow, optInLeftBars, optInRightBars, outBegIdx, outNBElement, outSwingHigh, &
   outSwingLow) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   integer, value :: optInLeftBars
   integer, value :: optInRightBars
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   integer, intent(inout) :: outSwingHigh(0:)
   integer, intent(inout) :: outSwingLow(0:)
   integer :: today
   integer :: outIdx
   integer :: lookbackTotal
   integer :: i
   real(dp) :: pivotHigh
   real(dp) :: pivotLow
   real(dp) :: otherHigh
   real(dp) :: otherLow
   real(dp) :: tempHigh
   real(dp) :: tempLow
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInLeftBars == TA_INTEGER_DEFAULT) then
      optInLeftBars = 2
   else if ((optInLeftBars < 1) .or. (optInLeftBars > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInRightBars == TA_INTEGER_DEFAULT) then
      optInRightBars = 2
   else if ((optInRightBars < 1) .or. (optInRightBars > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_FRACTAL_Lookback(optInLeftBars, optInRightBars)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   today = startIdx
   do while (today <= endIdx)
      pivotHigh = 0.0_dp
      pivotLow = 0.0_dp
      otherHigh = 0.0_dp
      otherLow = 0.0_dp
      do i = (optInLeftBars + optInRightBars), 0, -1
         tempHigh = inHigh((today - i))
         tempLow = inLow((today - i))
         if (i == optInRightBars) then
            pivotHigh = tempHigh
            pivotLow = tempLow
         else if (i == (optInLeftBars + optInRightBars)) then
            otherHigh = tempHigh
            otherLow = tempLow
         else
            if (tempHigh > otherHigh) then
               otherHigh = tempHigh
            end if
            if (tempLow < otherLow) then
               otherLow = tempLow
            end if
         end if
      end do
      if (pivotHigh > otherHigh) then
         outSwingHigh(outIdx) = 100
      else
         outSwingHigh(outIdx) = 0
      end if
      if (pivotLow < otherLow) then
         outSwingLow(outIdx) = 100
      else
         outSwingLow(outIdx) = 0
      end if
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_FRACTAL

end module ta_func_fractal
