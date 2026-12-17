!> Commodity Channel Index (Momentum Indicators): TA-Lib's TA_CCI,
!> translated from its C source (src/ta_func/ta_CCI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cci
use ta_common
use ta_defs
implicit none
private
public :: TA_CCI_Lookback, TA_CCI

contains

integer function TA_CCI_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_CCI_Lookback

integer function TA_CCI(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: tempReal
   real(dp) :: tempReal2
   real(dp) :: tempReal3
   real(dp) :: theAverage
   real(dp) :: lastValue
   real(dp) :: periodTotal
   real(dp) :: periodPeak
   real(dp) :: prevValue
   integer :: i
   integer :: j
   integer :: k
   integer :: outIdx
   integer :: lookbackTotal
   integer :: sumDirty
   integer :: flatRun
   real(dp) :: local_circBuffer(0:30 - 1)
   real(dp), allocatable :: circBuffer(:)
   integer :: circBuffer_Idx
   integer :: maxIdx_circBuffer
   ta_ret = 0
   if (allocated(circBuffer)) deallocate (circBuffer)
   allocate (circBuffer(0:(30) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = optInTimePeriod - 1
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 192
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(circBuffer)) deallocate (circBuffer)
      allocate (circBuffer(0:optInTimePeriod - 1))
      if (.not. allocated(circBuffer)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(circBuffer)) deallocate (circBuffer)
      allocate (circBuffer(0:(30) - 1))
   end if
   maxIdx_circBuffer = optInTimePeriod - 1
   circBuffer_Idx = 0
   i = startIdx - lookbackTotal
   if (optInTimePeriod > 1) then
      do while (i < startIdx)
         circBuffer(circBuffer_Idx) = ((inHigh(i) + inLow(i)) + inClose(i)) / 3
         i = i + 1
         circBuffer_Idx = circBuffer_Idx + 1
         if (circBuffer_Idx > maxIdx_circBuffer) then
            circBuffer_Idx = 0
         end if
      end do
   end if
   prevValue = ((inHigh((startIdx - 1)) + inLow((startIdx - 1))) + inClose((startIdx - 1))) / 3
   flatRun = 0
   k = startIdx - 1
   do while ((k > (startIdx - lookbackTotal)) .and. ((((inHigh((k - 1)) + inLow((k - 1))) + inClose((k - 1))) / 3) == prevValue))
      flatRun = flatRun + 1
      k = k - 1
   end do
   outIdx = 0
   periodTotal = 0.0_dp
   periodPeak = 0.0_dp
   sumDirty = 0
   do
      lastValue = ((inHigh(i) + inLow(i)) + inClose(i)) / 3
      if (lastValue == prevValue) then
         if (flatRun < optInTimePeriod) then
            flatRun = flatRun + 1
         end if
      else
         flatRun = 0
      end if
      prevValue = lastValue
      if ((circBuffer_Idx /= (optInTimePeriod - 1)) .and. (lastValue /= circBuffer(circBuffer_Idx))) then
         periodTotal = periodTotal + (lastValue - circBuffer(circBuffer_Idx))
         sumDirty = 1
      end if
      circBuffer(circBuffer_Idx) = lastValue
      tempReal = abs(periodTotal)
      periodPeak = merge(tempReal, periodPeak, (tempReal > periodPeak))
      if (((circBuffer_Idx == (optInTimePeriod - 1)) .or. (.not. (periodPeak <= (1.5_dp * tempReal)))) .or. ((sumDirty /= 0)  &
         .and. (flatRun >= (optInTimePeriod - 1)))) then
         tempReal = 0
         do j = 0, circBuffer_Idx - 1
            tempReal = tempReal + circBuffer(j)
         end do
         tempReal = tempReal + lastValue
         do j = (circBuffer_Idx + 1), optInTimePeriod - 1
            tempReal = tempReal + circBuffer(j)
         end do
         periodTotal = tempReal
         periodPeak = abs(tempReal)
         sumDirty = 0
      end if
      theAverage = periodTotal / optInTimePeriod
      tempReal2 = 0
      do j = 0, circBuffer_Idx - 1
         tempReal2 = tempReal2 + abs((circBuffer(j) - theAverage))
      end do
      tempReal2 = tempReal2 + abs((lastValue - theAverage))
      do j = (circBuffer_Idx + 1), optInTimePeriod - 1
         tempReal2 = tempReal2 + abs((circBuffer(j) - theAverage))
      end do
      tempReal2 = tempReal2 / optInTimePeriod
      tempReal = lastValue - theAverage
      tempReal3 = abs(theAverage)
      if (((.not. (abs(tempReal) <= (0.00000000000001_dp * tempReal3))) .and. (.not. (abs(tempReal2) <= (0.00000000000001_dp *  &
         tempReal3)))) .and. ((0.015_dp * tempReal2) /= 0.0_dp)) then
         outReal(outIdx) = tempReal / (0.015_dp * tempReal2)
         outIdx = outIdx + 1
      else
         outReal(outIdx) = 0.0_dp
         outIdx = outIdx + 1
      end if
      circBuffer_Idx = circBuffer_Idx + 1
      if (circBuffer_Idx > maxIdx_circBuffer) then
         circBuffer_Idx = 0
      end if
      i = i + 1
      if (.not. (i <= endIdx)) exit
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   if (allocated(circBuffer)) then
      if (allocated(circBuffer)) deallocate (circBuffer)
      if (allocated(circBuffer)) deallocate (circBuffer)
      allocate (circBuffer(0:(30) - 1))
   end if
   ta_ret = TA_SUCCESS
   return
end function TA_CCI

end module ta_func_cci
