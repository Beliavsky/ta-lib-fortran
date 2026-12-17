!> Coppock Curve (Momentum Indicators): TA-Lib's TA_COPPOCK,
!> translated from its C source (src/ta_func/ta_COPPOCK.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_coppock
use ta_common
use ta_defs
implicit none
private
public :: TA_COPPOCK_Lookback, TA_COPPOCK

contains

integer function TA_COPPOCK_Lookback(optInWMAPeriod, optInROC1Period, optInROC2Period) result(ta_ret)
   integer, value :: optInWMAPeriod
   integer, value :: optInROC1Period
   integer, value :: optInROC2Period
   ta_ret = 0
   if (optInWMAPeriod == TA_INTEGER_DEFAULT) then
      optInWMAPeriod = 10
   else if ((optInWMAPeriod < 1) .or. (optInWMAPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInROC1Period == TA_INTEGER_DEFAULT) then
      optInROC1Period = 11
   else if ((optInROC1Period < 1) .or. (optInROC1Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInROC2Period == TA_INTEGER_DEFAULT) then
      optInROC2Period = 14
   else if ((optInROC2Period < 1) .or. (optInROC2Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInROC1Period > optInROC2Period) then
      ta_ret = (optInROC1Period + optInWMAPeriod) - 1
      return
   end if
   ta_ret = (optInROC2Period + optInWMAPeriod) - 1
   return
end function TA_COPPOCK_Lookback

integer function TA_COPPOCK(startIdx, endIdx, inReal, optInWMAPeriod, optInROC1Period, optInROC2Period, outBegIdx, outNBElement,  &
   outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInWMAPeriod
   integer, value :: optInROC1Period
   integer, value :: optInROC2Period
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: outIdx
   integer :: inIdx
   integer :: lookbackTotal
   integer :: runEndIdx
   integer :: q
   integer :: ringWalk
   integer :: ringSize
   integer :: runLength
   integer :: roc1Idx
   integer :: roc2Idx
   real(dp) :: periodSum
   real(dp) :: periodSub
   real(dp) :: tempReal
   real(dp) :: tempReal2
   real(dp) :: trailingValue
   real(dp) :: rw
   real(dp) :: newestWeight
   real(dp) :: divider
   real(dp) :: base1
   real(dp) :: base2
   real(dp) :: roc1
   real(dp) :: roc2
   real(dp) :: local_sRing(0:50 - 1)
   real(dp), allocatable :: sRing(:)
   integer :: sRing_Idx
   integer :: maxIdx_sRing
   ta_ret = 0
   if (allocated(sRing)) deallocate (sRing)
   allocate (sRing(0:(50) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInWMAPeriod == TA_INTEGER_DEFAULT) then
      optInWMAPeriod = 10
   else if ((optInWMAPeriod < 1) .or. (optInWMAPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInROC1Period == TA_INTEGER_DEFAULT) then
      optInROC1Period = 11
   else if ((optInROC1Period < 1) .or. (optInROC1Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInROC2Period == TA_INTEGER_DEFAULT) then
      optInROC2Period = 14
   else if ((optInROC2Period < 1) .or. (optInROC2Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_COPPOCK_Lookback(optInWMAPeriod, optInROC1Period, optInROC2Period)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   newestWeight = real(optInWMAPeriod, dp)
   divider = (real(optInWMAPeriod, dp) * (optInWMAPeriod + 1)) / 2.0_dp
   outIdx = 0
   ringSize = optInWMAPeriod - 1
   if (ringSize < 1) then
      ringSize = 1
   end if
   if (ringSize < 1) then
      ta_ret = TA_INTERNAL_ERROR + 420
      return
   end if
   if (ringSize > ((50))) then
      if (allocated(sRing)) deallocate (sRing)
      allocate (sRing(0:ringSize - 1))
      if (.not. allocated(sRing)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(sRing)) deallocate (sRing)
      allocate (sRing(0:(50) - 1))
   end if
   maxIdx_sRing = ringSize - 1
   sRing_Idx = 0
   sRing(0) = 0.0_dp
   inIdx = startIdx - (optInWMAPeriod - 1)
   roc1Idx = inIdx - optInROC1Period
   roc2Idx = inIdx - optInROC2Period
   do while (inIdx < startIdx)
      base1 = inReal(roc1Idx)
      roc1Idx = roc1Idx + 1
      base2 = inReal(roc2Idx)
      roc2Idx = roc2Idx + 1
      roc1 = merge((((inReal(inIdx) / base1) - 1.0_dp) * 100.0_dp), 0.0_dp, (base1 /= 0.0_dp))
      roc2 = merge((((inReal(inIdx) / base2) - 1.0_dp) * 100.0_dp), 0.0_dp, (base2 /= 0.0_dp))
      tempReal = roc1 + roc2
      sRing(sRing_Idx) = tempReal
      sRing_Idx = sRing_Idx + 1
      if (sRing_Idx > maxIdx_sRing) then
         sRing_Idx = 0
      end if
      inIdx = inIdx + 1
   end do
   do while (inIdx <= endIdx)
      base1 = inReal(roc1Idx)
      roc1Idx = roc1Idx + 1
      base2 = inReal(roc2Idx)
      roc2Idx = roc2Idx + 1
      roc1 = merge((((inReal(inIdx) / base1) - 1.0_dp) * 100.0_dp), 0.0_dp, (base1 /= 0.0_dp))
      roc2 = merge((((inReal(inIdx) / base2) - 1.0_dp) * 100.0_dp), 0.0_dp, (base2 /= 0.0_dp))
      tempReal = roc1 + roc2
      periodSub = 0.0_dp
      periodSum = 0.0_dp
      rw = 1.0_dp
      ringWalk = sRing_Idx
      do q = 0, ringSize - 1
         tempReal2 = sRing(ringWalk)
         periodSub = periodSub + tempReal2
         periodSum = periodSum + (tempReal2 * rw)
         rw = rw + 1
         ringWalk = ringWalk + 1
         if (ringWalk >= ringSize) then
            ringWalk = 0
         end if
      end do
      periodSub = periodSub + tempReal
      periodSum = periodSum + (tempReal * newestWeight)
      trailingValue = sRing(sRing_Idx)
      sRing(sRing_Idx) = tempReal
      sRing_Idx = sRing_Idx + 1
      if (sRing_Idx > maxIdx_sRing) then
         sRing_Idx = 0
      end if
      if (optInWMAPeriod == 1) then
         outReal(outIdx) = tempReal
      else
         outReal(outIdx) = periodSum / divider
      end if
      outIdx = outIdx + 1
      inIdx = inIdx + 1
      runLength = 0
      if (optInWMAPeriod > 1) then
         runLength = (6 * optInWMAPeriod) - 1
      end if
      if (runLength > ((endIdx + 1) - inIdx)) then
         runLength = (endIdx + 1) - inIdx
      end if
      runEndIdx = inIdx + runLength
      do while (inIdx < runEndIdx)
         base1 = inReal(roc1Idx)
         roc1Idx = roc1Idx + 1
         base2 = inReal(roc2Idx)
         roc2Idx = roc2Idx + 1
         roc1 = merge((((inReal(inIdx) / base1) - 1.0_dp) * 100.0_dp), 0.0_dp, (base1 /= 0.0_dp))
         roc2 = merge((((inReal(inIdx) / base2) - 1.0_dp) * 100.0_dp), 0.0_dp, (base2 /= 0.0_dp))
         inIdx = inIdx + 1
         tempReal = roc1 + roc2
         periodSum = periodSum + ((tempReal * newestWeight) - periodSub)
         periodSub = periodSub + (tempReal - trailingValue)
         trailingValue = sRing(sRing_Idx)
         sRing(sRing_Idx) = tempReal
         sRing_Idx = sRing_Idx + 1
         if (sRing_Idx > maxIdx_sRing) then
            sRing_Idx = 0
         end if
         outReal(outIdx) = periodSum / divider
         outIdx = outIdx + 1
      end do
   end do
   if (allocated(sRing)) then
      if (allocated(sRing)) deallocate (sRing)
      if (allocated(sRing)) deallocate (sRing)
      allocate (sRing(0:(50) - 1))
   end if
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_COPPOCK

end module ta_func_coppock
