!> Accelerator/Decelerator Oscillator (Momentum Indicators): TA-Lib's TA_AC,
!> translated from its C source (src/ta_func/ta_AC.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_ac
use ta_common
use ta_defs
use ta_func_ao
use ta_func_sma
implicit none
private
public :: TA_AC_Lookback, TA_AC

contains

integer function TA_AC_Lookback(optInFastPeriod, optInSlowPeriod, optInSignalPeriod) result(ta_ret)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInSignalPeriod
   ta_ret = 0
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 5
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 34
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 5
   else if ((optInSignalPeriod < 2) .or. (optInSignalPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_AO_Lookback(optInFastPeriod, optInSlowPeriod) + TA_SMA_Lookback(optInSignalPeriod)
   return
end function TA_AC_Lookback

integer function TA_AC(startIdx, endIdx, inHigh, inLow, optInFastPeriod, optInSlowPeriod, optInSignalPeriod, outBegIdx,  &
   outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInSignalPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: sumFast
   real(dp) :: sumSlow
   real(dp) :: sumSignal
   real(dp) :: medianPrice
   real(dp) :: osc
   real(dp) :: tempReal
   integer :: i
   integer :: outIdx
   integer :: trailingFastIdx
   integer :: trailingSlowIdx
   integer :: oscStartIdx
   integer :: lookbackTotal
   real(dp) :: local_oscBuffer(0:32 - 1)
   real(dp), allocatable :: oscBuffer(:)
   integer :: oscBuffer_Idx
   integer :: maxIdx_oscBuffer
   ta_ret = 0
   if (allocated(oscBuffer)) deallocate (oscBuffer)
   allocate (oscBuffer(0:(32) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 5
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 34
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 5
   else if ((optInSignalPeriod < 2) .or. (optInSignalPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_AC_Lookback(optInFastPeriod, optInSlowPeriod, optInSignalPeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInSignalPeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 181
      return
   end if
   if (optInSignalPeriod > ((32))) then
      if (allocated(oscBuffer)) deallocate (oscBuffer)
      allocate (oscBuffer(0:optInSignalPeriod - 1))
      if (.not. allocated(oscBuffer)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(oscBuffer)) deallocate (oscBuffer)
      allocate (oscBuffer(0:(32) - 1))
   end if
   maxIdx_oscBuffer = optInSignalPeriod - 1
   oscBuffer_Idx = 0
   oscStartIdx = startIdx - (optInSignalPeriod - 1)
   sumFast = 0.0_dp
   sumSlow = 0.0_dp
   sumSignal = 0.0_dp
   trailingFastIdx = oscStartIdx - (optInFastPeriod - 1)
   trailingSlowIdx = oscStartIdx - (optInSlowPeriod - 1)
   i = startIdx - lookbackTotal
   do while (i < oscStartIdx)
      medianPrice = (inHigh(i) + inLow(i)) / 2.0_dp
      if (i >= trailingFastIdx) then
         sumFast = sumFast + medianPrice
      end if
      if (i >= trailingSlowIdx) then
         sumSlow = sumSlow + medianPrice
      end if
      i = i + 1
   end do
   do while (i < startIdx)
      medianPrice = (inHigh(i) + inLow(i)) / 2.0_dp
      sumFast = sumFast + medianPrice
      sumSlow = sumSlow + medianPrice
      osc = (sumFast / real(optInFastPeriod, dp)) - (sumSlow / real(optInSlowPeriod, dp))
      sumFast = sumFast - ((inHigh(trailingFastIdx) + inLow(trailingFastIdx)) / 2.0_dp)
      sumSlow = sumSlow - ((inHigh(trailingSlowIdx) + inLow(trailingSlowIdx)) / 2.0_dp)
      trailingFastIdx = trailingFastIdx + 1
      trailingSlowIdx = trailingSlowIdx + 1
      i = i + 1
      oscBuffer(oscBuffer_Idx) = osc
      sumSignal = sumSignal + osc
      oscBuffer_Idx = oscBuffer_Idx + 1
      if (oscBuffer_Idx > maxIdx_oscBuffer) then
         oscBuffer_Idx = 0
      end if
   end do
   outIdx = 0
   do while (i <= endIdx)
      medianPrice = (inHigh(i) + inLow(i)) / 2.0_dp
      sumFast = sumFast + medianPrice
      sumSlow = sumSlow + medianPrice
      osc = (sumFast / real(optInFastPeriod, dp)) - (sumSlow / real(optInSlowPeriod, dp))
      sumFast = sumFast - ((inHigh(trailingFastIdx) + inLow(trailingFastIdx)) / 2.0_dp)
      sumSlow = sumSlow - ((inHigh(trailingSlowIdx) + inLow(trailingSlowIdx)) / 2.0_dp)
      trailingFastIdx = trailingFastIdx + 1
      trailingSlowIdx = trailingSlowIdx + 1
      i = i + 1
      oscBuffer(oscBuffer_Idx) = osc
      sumSignal = sumSignal + osc
      tempReal = osc - (sumSignal / real(optInSignalPeriod, dp))
      oscBuffer_Idx = oscBuffer_Idx + 1
      if (oscBuffer_Idx > maxIdx_oscBuffer) then
         oscBuffer_Idx = 0
      end if
      sumSignal = sumSignal - oscBuffer(oscBuffer_Idx)
      outReal(outIdx) = tempReal
      outIdx = outIdx + 1
   end do
   if (allocated(oscBuffer)) then
      if (allocated(oscBuffer)) deallocate (oscBuffer)
      if (allocated(oscBuffer)) deallocate (oscBuffer)
      allocate (oscBuffer(0:(32) - 1))
   end if
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_AC

end module ta_func_ac
