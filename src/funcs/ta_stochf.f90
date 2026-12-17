!> Stochastic Fast (Momentum Indicators): TA-Lib's TA_STOCHF,
!> translated from its C source (src/ta_func/ta_STOCHF.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_stochf
use ta_common
use ta_defs
use ta_func_ma
implicit none
private
public :: TA_STOCHF_Lookback, TA_STOCHF

contains

integer function TA_STOCHF_Lookback(optInFastK_Period, optInFastD_Period, optInFastD_MAType) result(ta_ret)
   integer, value :: optInFastK_Period
   integer, value :: optInFastD_Period
   integer, value :: optInFastD_MAType
   integer :: retValue
   ta_ret = 0
   if (optInFastK_Period == TA_INTEGER_DEFAULT) then
      optInFastK_Period = 5
   else if ((optInFastK_Period < 1) .or. (optInFastK_Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInFastD_Period == TA_INTEGER_DEFAULT) then
      optInFastD_Period = 3
   else if ((optInFastD_Period < 1) .or. (optInFastD_Period > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInFastD_MAType == TA_INTEGER_DEFAULT) .or. (optInFastD_MAType == TA_MAType_DEFAULT)) then
      optInFastD_MAType = 0
   else if ((optInFastD_MAType < 0) .or. (optInFastD_MAType > 16)) then
      ta_ret = -1
      return
   end if
   retValue = optInFastK_Period - 1
   retValue = retValue + TA_MA_Lookback(optInFastD_Period, optInFastD_MAType)
   ta_ret = retValue
   return
end function TA_STOCHF_Lookback

integer function TA_STOCHF(startIdx, endIdx, inHigh, inLow, inClose, optInFastK_Period, optInFastD_Period, optInFastD_MAType,  &
   outBegIdx, outNBElement, outFastK, outFastD) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInFastK_Period
   integer, value :: optInFastD_Period
   integer, value :: optInFastD_MAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outFastK(0:)
   real(dp), intent(inout) :: outFastD(0:)
   integer :: retCode
   real(dp) :: lowest
   real(dp) :: highest
   real(dp) :: tmp
   real(dp), allocatable :: tempBuffer(:)
   integer :: outIdx
   integer :: lowestIdx
   integer :: highestIdx
   integer :: lookbackTotal
   integer :: lookbackK
   integer :: lookbackFastD
   integer :: trailingIdx
   integer :: today
   integer :: i
   integer :: fastDIdx
   integer :: bufferIsAllocated
   logical :: ta_cond
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInFastK_Period == TA_INTEGER_DEFAULT) then
      optInFastK_Period = 5
   else if ((optInFastK_Period < 1) .or. (optInFastK_Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInFastD_Period == TA_INTEGER_DEFAULT) then
      optInFastD_Period = 3
   else if ((optInFastD_Period < 1) .or. (optInFastD_Period > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInFastD_MAType == TA_INTEGER_DEFAULT) .or. (optInFastD_MAType == TA_MAType_DEFAULT)) then
      optInFastD_MAType = 0
   else if ((optInFastD_MAType < 0) .or. (optInFastD_MAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   i = 0
   lookbackK = optInFastK_Period - 1
   lookbackFastD = TA_MA_Lookback(optInFastD_Period, optInFastD_MAType)
   lookbackTotal = lookbackK + lookbackFastD
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      trailingIdx = 0
      fastDIdx = startIdx - lookbackK
   else
      trailingIdx = startIdx - lookbackTotal
      fastDIdx = lookbackFastD
   end if
   today = trailingIdx + lookbackK
   highestIdx = -1
   lowestIdx = highestIdx
   lowest = 0.0_dp
   highest = lowest
   bufferIsAllocated = 0
   bufferIsAllocated = 1
   if (allocated(tempBuffer)) deallocate (tempBuffer)
   allocate (tempBuffer(0:((endIdx - today) + 1) - 1))
   if (.not. allocated(tempBuffer)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   do while (today <= endIdx)
      tmp = inLow(today)
      if (lowestIdx < trailingIdx) then
         lowestIdx = trailingIdx
         lowest = inLow(lowestIdx)
         i = lowestIdx
         do
            i = i + 1
            ta_cond = i <= today
            if (.not. ta_cond) exit
            tmp = inLow(i)
            if (tmp < lowest) then
               lowestIdx = i
               lowest = tmp
            end if
         end do
      else if (tmp <= lowest) then
         lowestIdx = today
         lowest = tmp
      end if
      tmp = inHigh(today)
      if (highestIdx < trailingIdx) then
         highestIdx = trailingIdx
         highest = inHigh(highestIdx)
         i = highestIdx
         do
            i = i + 1
            ta_cond = i <= today
            if (.not. ta_cond) exit
            tmp = inHigh(i)
            if (tmp > highest) then
               highestIdx = i
               highest = tmp
            end if
         end do
      else if (tmp >= highest) then
         highestIdx = today
         highest = tmp
      end if
      if (.not. (abs((highest - lowest)) <= (0.00000000000001_dp * (abs(highest) + abs(lowest))))) then
         tempBuffer(outIdx) = ((inClose(today) - lowest) / (highest - lowest)) * 100.0_dp
         outIdx = outIdx + 1
      else
         tempBuffer(outIdx) = 0.0_dp
         outIdx = outIdx + 1
      end if
      trailingIdx = trailingIdx + 1
      today = today + 1
   end do
   retCode = TA_MA(fastDIdx, (outIdx - 1), tempBuffer, optInFastD_Period, optInFastD_MAType, outBegIdx, outNBElement, outFastD)
   if ((retCode /= TA_SUCCESS) .or. (outNBElement == 0)) then
      if (bufferIsAllocated /= 0) then
         if (allocated(tempBuffer)) deallocate (tempBuffer)
      end if
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   outFastK(0:0 + outNBElement - 1) = tempBuffer(fastDIdx:fastDIdx + outNBElement - 1)
   if (bufferIsAllocated /= 0) then
      if (allocated(tempBuffer)) deallocate (tempBuffer)
   end if
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_STOCHF

end module ta_func_stochf
