!> Williams' Accumulation/Distribution (Momentum Indicators): TA-Lib's TA_WAD,
!> translated from its C source (src/ta_func/ta_WAD.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_wad
use ta_common
use ta_defs
implicit none
private
public :: TA_WAD_Lookback, TA_WAD

contains

integer function TA_WAD_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 0
   return
end function TA_WAD_Lookback

integer function TA_WAD(startIdx, endIdx, inHigh, inLow, inClose, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: sum_2
   real(dp) :: prevClose
   real(dp) :: close
   real(dp) :: trueExtreme
   integer :: i
   integer :: outIdx
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   sum_2 = 0.0_dp
   outIdx = 0
   prevClose = inClose(startIdx)
   do i = startIdx, endIdx
      close = inClose(i)
      if (close > prevClose) then
         trueExtreme = inLow(i)
         if (prevClose < trueExtreme) then
            trueExtreme = prevClose
         end if
         sum_2 = sum_2 + (close - trueExtreme)
      else if (close < prevClose) then
         trueExtreme = inHigh(i)
         if (prevClose > trueExtreme) then
            trueExtreme = prevClose
         end if
         sum_2 = sum_2 + (close - trueExtreme)
      end if
      outReal(outIdx) = sum_2
      outIdx = outIdx + 1
      prevClose = close
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_WAD

end module ta_func_wad
