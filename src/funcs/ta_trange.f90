!> True Range (Volatility Indicators): TA-Lib's TA_TRANGE,
!> translated from its C source (src/ta_func/ta_TRANGE.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_trange
use ta_common
use ta_defs
implicit none
private
public :: TA_TRANGE_Lookback, TA_TRANGE

contains

integer function TA_TRANGE_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 1
   return
end function TA_TRANGE_Lookback

integer function TA_TRANGE(startIdx, endIdx, inHigh, inLow, inClose, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: today
   integer :: outIdx
   real(dp) :: val2
   real(dp) :: val3
   real(dp) :: greatest
   real(dp) :: tempCY
   real(dp) :: tempLT
   real(dp) :: tempHT
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (startIdx < 1) then
      startIdx = 1
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   today = startIdx
   do while (today <= endIdx)
      tempLT = inLow(today)
      tempHT = inHigh(today)
      tempCY = inClose((today - 1))
      greatest = tempHT - tempLT
      val2 = abs((tempCY - tempHT))
      if (val2 > greatest) then
         greatest = val2
      end if
      val3 = abs((tempCY - tempLT))
      if (val3 > greatest) then
         greatest = val3
      end if
      outReal(outIdx) = greatest
      outIdx = outIdx + 1
      today = today + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_TRANGE

end module ta_func_trange
