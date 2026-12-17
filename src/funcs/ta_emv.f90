!> Arms Ease of Movement (Volume Indicators): TA-Lib's TA_EMV,
!> translated from its C source (src/ta_func/ta_EMV.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_emv
use ta_common
use ta_defs
use ta_func_sma
implicit none
private
public :: TA_EMV_Lookback, TA_EMV

contains

integer function TA_EMV_Lookback(optInTimePeriod, optInVolumeDivisor) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInVolumeDivisor
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInVolumeDivisor == (-4e+37_dp)) then
      optInVolumeDivisor = 10000
   else if (.not. ((optInVolumeDivisor >= 1e0_dp) .and. (optInVolumeDivisor <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = 1 + TA_SMA_Lookback(optInTimePeriod)
   return
end function TA_EMV_Lookback

integer function TA_EMV(startIdx, endIdx, inHigh, inLow, inVolume, optInTimePeriod, optInVolumeDivisor, outBegIdx, outNBElement,  &
   outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inVolume(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInVolumeDivisor
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: periodTotal
   real(dp) :: prevMid
   real(dp) :: mid
   real(dp) :: range
   real(dp) :: boxRatio
   real(dp) :: raw
   real(dp) :: tempReal
   integer :: lookbackTotal
   integer :: outIdx
   integer :: i
   real(dp) :: local_rawBuffer(0:50 - 1)
   real(dp), allocatable :: rawBuffer(:)
   integer :: rawBuffer_Idx
   integer :: maxIdx_rawBuffer
   ta_ret = 0
   if (allocated(rawBuffer)) deallocate (rawBuffer)
   allocate (rawBuffer(0:(50) - 1))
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
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInVolumeDivisor == (-4e+37_dp)) then
      optInVolumeDivisor = 10000
   else if (.not. ((optInVolumeDivisor >= 1e0_dp) .and. (optInVolumeDivisor <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_EMV_Lookback(optInTimePeriod, optInVolumeDivisor)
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
      ta_ret = TA_INTERNAL_ERROR + 440
      return
   end if
   if (optInTimePeriod > ((50))) then
      if (allocated(rawBuffer)) deallocate (rawBuffer)
      allocate (rawBuffer(0:optInTimePeriod - 1))
      if (.not. allocated(rawBuffer)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(rawBuffer)) deallocate (rawBuffer)
      allocate (rawBuffer(0:(50) - 1))
   end if
   maxIdx_rawBuffer = optInTimePeriod - 1
   rawBuffer_Idx = 0
   i = startIdx - lookbackTotal
   prevMid = (inHigh(i) + inLow(i)) / 2.0_dp
   i = i + 1
   periodTotal = 0.0_dp
   do while (i < startIdx)
      mid = (inHigh(i) + inLow(i)) / 2.0_dp
      range = inHigh(i) - inLow(i)
      raw = 0.0_dp
      if (range /= 0.0_dp) then
         boxRatio = (inVolume(i) / optInVolumeDivisor) / range
         if (boxRatio /= 0.0_dp) then
            raw = (mid - prevMid) / boxRatio
         end if
      end if
      prevMid = mid
      i = i + 1
      rawBuffer(rawBuffer_Idx) = raw
      periodTotal = periodTotal + raw
      rawBuffer_Idx = rawBuffer_Idx + 1
      if (rawBuffer_Idx > maxIdx_rawBuffer) then
         rawBuffer_Idx = 0
      end if
   end do
   outIdx = 0
   do while (i <= endIdx)
      mid = (inHigh(i) + inLow(i)) / 2.0_dp
      range = inHigh(i) - inLow(i)
      raw = 0.0_dp
      if (range /= 0.0_dp) then
         boxRatio = (inVolume(i) / optInVolumeDivisor) / range
         if (boxRatio /= 0.0_dp) then
            raw = (mid - prevMid) / boxRatio
         end if
      end if
      prevMid = mid
      i = i + 1
      rawBuffer(rawBuffer_Idx) = raw
      periodTotal = periodTotal + raw
      tempReal = periodTotal
      rawBuffer_Idx = rawBuffer_Idx + 1
      if (rawBuffer_Idx > maxIdx_rawBuffer) then
         rawBuffer_Idx = 0
      end if
      periodTotal = periodTotal - rawBuffer(rawBuffer_Idx)
      outReal(outIdx) = tempReal / real(optInTimePeriod, dp)
      outIdx = outIdx + 1
   end do
   if (allocated(rawBuffer)) then
      if (allocated(rawBuffer)) deallocate (rawBuffer)
      if (allocated(rawBuffer)) deallocate (rawBuffer)
      allocate (rawBuffer(0:(50) - 1))
   end if
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_EMV

end module ta_func_emv
