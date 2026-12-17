!> Volume Weighted Moving Average (Overlap Studies): TA-Lib's TA_VWMA,
!> translated from its C source (src/ta_func/ta_VWMA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_vwma
use ta_common
use ta_defs
implicit none
private
public :: TA_VWMA_Lookback, TA_VWMA

contains

integer function TA_VWMA_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 30
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_VWMA_Lookback

integer function TA_VWMA(startIdx, endIdx, inReal, inVolume, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   real(dp), intent(in) :: inVolume(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: sumPV
   real(dp) :: sumV
   real(dp) :: tempPV
   real(dp) :: tempV
   real(dp) :: tempReal
   real(dp) :: trailingVolume
   integer :: i
   integer :: outIdx
   integer :: trailingIdx
   integer :: lookbackTotal
   integer :: zeroCount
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
      optInTimePeriod = 30
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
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
   if (optInTimePeriod == 1) then
      outBegIdx = startIdx
      outIdx = 0
      i = startIdx
      do while (i <= endIdx)
         outReal(outIdx) = inReal(i)
         outIdx = outIdx + 1
         i = i + 1
      end do
      outNBElement = outIdx
      ta_ret = TA_SUCCESS
      return
   end if
   sumPV = 0.0_dp
   sumV = 0.0_dp
   trailingIdx = startIdx - lookbackTotal
   zeroCount = 0
   i = trailingIdx
   if (optInTimePeriod > 1) then
      do while (i < startIdx)
         tempReal = inReal(i) * inVolume(i)
         sumPV = sumPV + tempReal
         sumV = sumV + inVolume(i)
         zeroCount = zeroCount + merge(1, 0, (abs(inVolume(i)) <= 0.0_dp))
         i = i + 1
      end do
   end if
   outIdx = 0
   do while (i <= endIdx)
      tempReal = inReal(i) * inVolume(i)
      sumPV = sumPV + tempReal
      sumV = sumV + inVolume(i)
      zeroCount = zeroCount + merge(1, 0, (abs(inVolume(i)) <= 0.0_dp))
      i = i + 1
      trailingVolume = inVolume(trailingIdx)
      tempReal = inReal(trailingIdx) * trailingVolume
      if (.not. (.not. (zeroCount >= optInTimePeriod))) then
         tempPV = 0.0_dp
         tempV = 0.0_dp
         sumPV = 0.0_dp - tempReal
         sumV = 0.0_dp - trailingVolume
         outReal(outIdx) = (tempPV / real(optInTimePeriod, dp)) / (tempV / real(optInTimePeriod, dp))
      else
         tempPV = sumPV
         tempV = sumV
         sumPV = sumPV - tempReal
         sumV = sumV - trailingVolume
         outReal(outIdx) = (tempPV / real(optInTimePeriod, dp)) / (tempV / real(optInTimePeriod, dp))
      end if
      zeroCount = zeroCount - merge(1, 0, (abs(trailingVolume) <= 0.0_dp))
      trailingIdx = trailingIdx + 1
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_VWMA

end module ta_func_vwma
