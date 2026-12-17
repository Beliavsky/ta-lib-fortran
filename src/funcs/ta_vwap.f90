!> Volume Weighted Average Price (Volume Indicators): TA-Lib's TA_VWAP,
!> translated from its C source (src/ta_func/ta_VWAP.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_vwap
use ta_common
use ta_defs
implicit none
private
public :: TA_VWAP_Lookback, TA_VWAP

contains

integer function TA_VWAP_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 0
   return
end function TA_VWAP_Lookback

integer function TA_VWAP(startIdx, endIdx, inHigh, inLow, inClose, inVolume, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   real(dp), intent(in) :: inVolume(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: sumPV
   real(dp) :: sumV
   real(dp) :: typPrice
   real(dp) :: volume
   real(dp) :: tempReal
   real(dp) :: vwap
   integer :: outIdx
   integer :: i
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   sumPV = 0.0_dp
   sumV = 0.0_dp
   vwap = 0.0_dp
   outIdx = 0
   do i = startIdx, endIdx
      typPrice = ((inHigh(i) + inLow(i)) + inClose(i)) / 3.0_dp
      volume = inVolume(i)
      tempReal = typPrice * volume
      if (ieee_is_finite(typPrice) .and. ieee_is_finite(volume)) then
         sumPV = sumPV + tempReal
         sumV = sumV + volume
      end if
      if (sumV > 0.0_dp) then
         vwap = sumPV / sumV
      end if
      outReal(outIdx) = vwap
      outIdx = outIdx + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_VWAP

end module ta_func_vwap
