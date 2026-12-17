!> Negative Volume Index (Volume Indicators): TA-Lib's TA_NVI,
!> translated from its C source (src/ta_func/ta_NVI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_nvi
use ta_common
use ta_defs
implicit none
private
public :: TA_NVI_Lookback, TA_NVI

contains

integer function TA_NVI_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 0
   return
end function TA_NVI_Lookback

integer function TA_NVI(startIdx, endIdx, inClose, inVolume, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inClose(0:)
   real(dp), intent(in) :: inVolume(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: i
   integer :: outIdx
   real(dp) :: prevNVI
   real(dp) :: prevClose
   real(dp) :: prevVolume
   real(dp) :: tempClose
   real(dp) :: tempVolume
   real(dp) :: tempNVI
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   prevNVI = 1000.0_dp
   prevClose = inClose(startIdx)
   prevVolume = inVolume(startIdx)
   outIdx = 0
   do i = startIdx, endIdx
      tempClose = inClose(i)
      tempVolume = inVolume(i)
      if ((tempVolume < prevVolume) .and. (prevClose /= 0.0_dp)) then
         tempNVI = prevNVI
         tempNVI = tempNVI + (((tempClose - prevClose) / prevClose) * tempNVI)
         if (ieee_is_finite(tempNVI)) then
            prevNVI = tempNVI
         end if
      end if
      outReal(outIdx) = prevNVI
      outIdx = outIdx + 1
      prevClose = tempClose
      prevVolume = tempVolume
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_NVI

end module ta_func_nvi
