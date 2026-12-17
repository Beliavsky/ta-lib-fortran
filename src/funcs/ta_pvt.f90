!> Price Volume Trend (Volume Indicators): TA-Lib's TA_PVT,
!> translated from its C source (src/ta_func/ta_PVT.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_pvt
use ta_common
use ta_defs
implicit none
private
public :: TA_PVT_Lookback, TA_PVT

contains

integer function TA_PVT_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 0
   return
end function TA_PVT_Lookback

integer function TA_PVT(startIdx, endIdx, inClose, inVolume, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inClose(0:)
   real(dp), intent(in) :: inVolume(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: i
   integer :: outIdx
   real(dp) :: prevPVT
   real(dp) :: prevClose
   real(dp) :: tempClose
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   prevPVT = 0.0_dp
   prevClose = inClose(startIdx)
   outIdx = 0
   do i = startIdx, endIdx
      tempClose = inClose(i)
      if (prevClose /= 0.0_dp) then
         prevPVT = prevPVT + (((tempClose - prevClose) / prevClose) * inVolume(i))
      end if
      outReal(outIdx) = prevPVT
      outIdx = outIdx + 1
      prevClose = tempClose
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_PVT

end module ta_func_pvt
