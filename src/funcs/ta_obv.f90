!> On Balance Volume (Volume Indicators): TA-Lib's TA_OBV,
!> translated from its C source (src/ta_func/ta_OBV.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_obv
use ta_common
use ta_defs
implicit none
private
public :: TA_OBV_Lookback, TA_OBV

contains

integer function TA_OBV_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 0
   return
end function TA_OBV_Lookback

integer function TA_OBV(startIdx, endIdx, inReal, inVolume, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   real(dp), intent(in) :: inVolume(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: i
   integer :: outIdx
   real(dp) :: prevReal
   real(dp) :: tempReal
   real(dp) :: prevOBV
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   prevOBV = inVolume(startIdx)
   prevReal = inReal(startIdx)
   outIdx = 0
   do i = startIdx, endIdx
      tempReal = inReal(i)
      prevOBV = prevOBV + merge(inVolume(i), merge((-inVolume(i)), (-0.0_dp), (tempReal < prevReal)), (prevReal < tempReal))
      outReal(outIdx) = prevOBV
      outIdx = outIdx + 1
      prevReal = tempReal
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_OBV

end module ta_func_obv
