!> Chaikin A/D Line (Volume Indicators): TA-Lib's TA_AD,
!> translated from its C source (src/ta_func/ta_AD.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_ad
use ta_common
use ta_defs
implicit none
private
public :: TA_AD_Lookback, TA_AD

contains

integer function TA_AD_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 0
   return
end function TA_AD_Lookback

integer function TA_AD(startIdx, endIdx, inHigh, inLow, inClose, inVolume, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   real(dp), intent(in) :: inVolume(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: nbBar
   integer :: currentBar
   integer :: outIdx
   real(dp) :: high
   real(dp) :: low
   real(dp) :: close
   real(dp) :: tmp
   real(dp) :: ad
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   nbBar = (endIdx - startIdx) + 1
   outNBElement = nbBar
   outBegIdx = startIdx
   currentBar = startIdx
   outIdx = 0
   ad = 0.0_dp
   do while (nbBar /= 0)
      high = inHigh(currentBar)
      low = inLow(currentBar)
      tmp = high - low
      close = inClose(currentBar)
      if (tmp > 0.0_dp) then
         ad = ad + ((((close - low) - (high - close)) / tmp) * inVolume(currentBar))
      end if
      outReal(outIdx) = ad
      outIdx = outIdx + 1
      currentBar = currentBar + 1
      nbBar = nbBar - 1
   end do
   ta_ret = TA_SUCCESS
   return
end function TA_AD

end module ta_func_ad
