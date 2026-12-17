!> Positive Volume Index (Volume Indicators): TA-Lib's TA_PVI,
!> translated from its C source (src/ta_func/ta_PVI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_pvi
use ta_common
use ta_defs
implicit none
private
public :: TA_PVI_Lookback, TA_PVI

contains

integer function TA_PVI_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 0
   return
end function TA_PVI_Lookback

integer function TA_PVI(startIdx, endIdx, inClose, inVolume, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inClose(0:)
   real(dp), intent(in) :: inVolume(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: i
   integer :: outIdx
   real(dp) :: prevPVI
   real(dp) :: prevClose
   real(dp) :: prevVolume
   real(dp) :: tempClose
   real(dp) :: tempVolume
   real(dp) :: tempPVI
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   prevPVI = 1000.0_dp
   prevClose = inClose(startIdx)
   prevVolume = inVolume(startIdx)
   outIdx = 0
   do i = startIdx, endIdx
      tempClose = inClose(i)
      tempVolume = inVolume(i)
      if ((tempVolume > prevVolume) .and. (prevClose /= 0.0_dp)) then
         tempPVI = prevPVI
         tempPVI = tempPVI + (((tempClose - prevClose) / prevClose) * tempPVI)
         if (ieee_is_finite(tempPVI)) then
            prevPVI = tempPVI
         end if
      end if
      outReal(outIdx) = prevPVI
      outIdx = outIdx + 1
      prevClose = tempClose
      prevVolume = tempVolume
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_PVI

end module ta_func_pvi
