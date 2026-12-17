!> Market Facilitation Index (Volume Indicators): TA-Lib's TA_MARKETFI,
!> translated from its C source (src/ta_func/ta_MARKETFI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_marketfi
use ta_common
use ta_defs
implicit none
private
public :: TA_MARKETFI_Lookback, TA_MARKETFI

contains

integer function TA_MARKETFI_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 0
   return
end function TA_MARKETFI_Lookback

integer function TA_MARKETFI(startIdx, endIdx, inHigh, inLow, inVolume, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inVolume(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: outIdx
   integer :: i
   real(dp) :: volume
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   outIdx = 0
   do i = startIdx, endIdx
      volume = inVolume(i)
      outReal(outIdx) = (inHigh(i) - inLow(i)) / volume
      if (volume == 0.0_dp) then
         outReal(outIdx) = 0.0_dp
      end if
      outIdx = outIdx + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MARKETFI

end module ta_func_marketfi
