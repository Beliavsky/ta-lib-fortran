!> Disparity Index (Momentum Indicators): TA-Lib's TA_DISPARITY,
!> translated from its C source (src/ta_func/ta_DISPARITY.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_disparity
use ta_common
use ta_defs
use ta_func_ma
implicit none
private
public :: TA_DISPARITY_Lookback, TA_DISPARITY

contains

integer function TA_DISPARITY_Lookback(optInTimePeriod, optInMAType) result(ta_ret)
   integer, value :: optInTimePeriod
   integer, value :: optInMAType
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInMAType == TA_INTEGER_DEFAULT) .or. (optInMAType == TA_MAType_DEFAULT)) then
      optInMAType = 0
   else if ((optInMAType < 0) .or. (optInMAType > 16)) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_MA_Lookback(optInTimePeriod, optInMAType)
   return
end function TA_DISPARITY_Lookback

integer function TA_DISPARITY(startIdx, endIdx, inReal, optInTimePeriod, optInMAType, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, value :: optInMAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp), allocatable :: tempBuffer(:)
   integer :: retCode
   real(dp) :: average
   integer :: isAllocated
   integer :: lookback
   integer :: windowed
   integer :: zeroRun
   integer :: beg
   integer :: nb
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
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInMAType == TA_INTEGER_DEFAULT) .or. (optInMAType == TA_MAType_DEFAULT)) then
      optInMAType = 0
   else if ((optInMAType < 0) .or. (optInMAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (TA_MA_Lookback(optInTimePeriod, optInMAType) > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   isAllocated = 0
   tempBuffer = outReal
   retCode = TA_MA(startIdx, endIdx, inReal, optInTimePeriod, optInMAType, outBegIdx, outNBElement, tempBuffer)
   if (retCode /= TA_SUCCESS) then
      if (isAllocated /= 0) then
         if (allocated(tempBuffer)) deallocate (tempBuffer)
      end if
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   lookback = TA_MA_Lookback(optInTimePeriod, optInMAType)
   beg = outBegIdx
   nb = outNBElement
   windowed = merge(1, 0, ((((optInMAType == TA_MAType_SMA) .or. (optInMAType == TA_MAType_WMA)) .or. (optInMAType ==  &
      TA_MAType_TRIMA)) .or. (optInMAType == TA_MAType_HMA)))
   if (windowed /= 0) then
      zeroRun = 0
      do i = (beg - lookback), beg - 1
         zeroRun = merge((zeroRun + 1), 0, (abs(inReal(i)) <= 0.0_dp))
      end do
      do i = 0, nb - 1
         zeroRun = merge((zeroRun + 1), 0, (abs(inReal((beg + i))) <= 0.0_dp))
         if (zeroRun > lookback) then
            zeroRun = lookback
            tempBuffer(i) = 0.0_dp
         end if
      end do
   end if
   do i = 0, nb - 1
      average = tempBuffer(i)
      outReal(i) = ((inReal((beg + i)) - average) / average) * 100.0_dp
      if (average == 0.0_dp) then
         outReal(i) = 0.0_dp
      end if
   end do
   if (isAllocated /= 0) then
      if (allocated(tempBuffer)) deallocate (tempBuffer)
   end if
   ta_ret = TA_SUCCESS
   return
end function TA_DISPARITY

end module ta_func_disparity
