!> Hull Moving Average (Overlap Studies): TA-Lib's TA_HMA,
!> translated from its C source (src/ta_func/ta_HMA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_hma
use ta_common
use ta_defs
use ta_func_wma
implicit none
private
public :: TA_HMA_Lookback, TA_HMA

contains

integer function TA_HMA_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   integer :: sqrtPeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   sqrtPeriod = int(sqrt(real(optInTimePeriod, dp)))
   ta_ret = TA_WMA_Lookback(optInTimePeriod) + TA_WMA_Lookback(sqrtPeriod)
   return
end function TA_HMA_Lookback

integer function TA_HMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: lookbackTotal
   integer :: lookbackSqrt
   integer :: halfPeriod
   integer :: sqrtPeriod
   integer :: ringSize
   integer :: wmaStartIdx
   integer :: today
   integer :: outIdx
   integer :: runEndIdx
   integer :: runLength
   real(dp) :: dividerFull
   real(dp) :: dividerHalf
   real(dp) :: dividerSqrt
   integer :: trailingIdxFull
   integer :: trailingIdxHalf
   real(dp) :: periodSubFull
   real(dp) :: periodSumFull
   real(dp) :: trailingFull
   real(dp) :: periodSubHalf
   real(dp) :: periodSumHalf
   real(dp) :: trailingHalf
   real(dp) :: subHalf
   real(dp) :: periodSubSqrt
   real(dp) :: periodSumSqrt
   real(dp) :: tempReal
   real(dp) :: fullOut
   real(dp) :: halfOut
   real(dp) :: diffReal
   integer :: jFull
   integer :: jHalf
   integer :: q
   integer :: ringWalk
   integer :: lookbackFull
   integer :: lookbackHalf
   integer :: barsUntilAnchorFull
   integer :: barsUntilAnchorHalf
   integer :: barsUntilAnchorSqrt
   real(dp) :: tempReal2
   real(dp) :: weightFull
   real(dp) :: weightHalf
   real(dp) :: weightSqrt
   real(dp) :: rw
   real(dp) :: local_dRing(0:50 - 1)
   real(dp), allocatable :: dRing(:)
   integer :: dRing_Idx
   integer :: maxIdx_dRing
   ta_ret = 0
   if (allocated(dRing)) deallocate (dRing)
   allocate (dRing(0:(50) - 1))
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
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInTimePeriod == 1) then
      outBegIdx = startIdx
      outIdx = 0
      today = startIdx
      do while (today <= endIdx)
         outReal(outIdx) = inReal(today)
         outIdx = outIdx + 1
         today = today + 1
      end do
      outNBElement = outIdx
      ta_ret = TA_SUCCESS
      return
   end if
   halfPeriod = optInTimePeriod / 2
   sqrtPeriod = int(sqrt(real(optInTimePeriod, dp)))
   lookbackSqrt = TA_WMA_Lookback(sqrtPeriod)
   lookbackTotal = TA_WMA_Lookback(optInTimePeriod) + lookbackSqrt
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   wmaStartIdx = startIdx - lookbackSqrt
   weightFull = real(optInTimePeriod, dp)
   dividerFull = (real(optInTimePeriod, dp) * (optInTimePeriod + 1)) / 2.0_dp
   lookbackFull = optInTimePeriod - 1
   periodSubFull = 0.0_dp
   periodSumFull = 0.0_dp
   trailingIdxFull = wmaStartIdx - lookbackFull
   barsUntilAnchorFull = 1
   trailingFull = 0.0_dp
   outIdx = 0
   if ((optInTimePeriod == 2) .or. (optInTimePeriod == 3)) then
      do today = startIdx, endIdx
         tempReal = inReal(today)
         barsUntilAnchorFull = barsUntilAnchorFull - 1
         if (barsUntilAnchorFull <= 0) then
            barsUntilAnchorFull = 6 * optInTimePeriod
            periodSubFull = 0.0_dp
            periodSumFull = 0.0_dp
            rw = 1.0_dp
            do jFull = (today - lookbackFull), today
               tempReal2 = inReal(jFull)
               periodSubFull = periodSubFull + tempReal2
               periodSumFull = periodSumFull + (tempReal2 * rw)
               rw = rw + 1
            end do
         else
            periodSumFull = periodSumFull - (periodSubFull - (tempReal * weightFull))
            periodSubFull = periodSubFull + (tempReal - trailingFull)
         end if
         trailingFull = inReal(trailingIdxFull)
         trailingIdxFull = trailingIdxFull + 1
         fullOut = periodSumFull / dividerFull
         outReal(outIdx) = (2.0_dp * tempReal) - fullOut
         outIdx = outIdx + 1
      end do
   else
      weightHalf = real(halfPeriod, dp)
      weightSqrt = real(sqrtPeriod, dp)
      dividerHalf = (real(halfPeriod, dp) * (halfPeriod + 1)) / 2.0_dp
      dividerSqrt = (real(sqrtPeriod, dp) * (sqrtPeriod + 1)) / 2.0_dp
      lookbackHalf = halfPeriod - 1
      periodSubHalf = 0.0_dp
      periodSumHalf = 0.0_dp
      trailingIdxHalf = wmaStartIdx - lookbackHalf
      barsUntilAnchorHalf = 1
      trailingHalf = 0.0_dp
      ringSize = sqrtPeriod
      if (ringSize < 1) then
         ta_ret = TA_INTERNAL_ERROR + 319
         return
      end if
      if (ringSize > ((50))) then
         if (allocated(dRing)) deallocate (dRing)
         allocate (dRing(0:ringSize - 1))
         if (.not. allocated(dRing)) then
            ta_ret = TA_ALLOC_ERR
            return
         end if
      else
         if (allocated(dRing)) deallocate (dRing)
         allocate (dRing(0:(50) - 1))
      end if
      maxIdx_dRing = ringSize - 1
      dRing_Idx = 0
      dRing((ringSize - 1)) = 0.0_dp
      do today = wmaStartIdx, startIdx - 1
         tempReal = inReal(today)
         barsUntilAnchorFull = barsUntilAnchorFull - 1
         if (barsUntilAnchorFull <= 0) then
            barsUntilAnchorFull = 6 * optInTimePeriod
            periodSubFull = 0.0_dp
            periodSumFull = 0.0_dp
            rw = 1.0_dp
            do jFull = (today - lookbackFull), today
               tempReal2 = inReal(jFull)
               periodSubFull = periodSubFull + tempReal2
               periodSumFull = periodSumFull + (tempReal2 * rw)
               rw = rw + 1
            end do
         else
            periodSumFull = periodSumFull - (periodSubFull - (tempReal * weightFull))
            periodSubFull = periodSubFull + (tempReal - trailingFull)
         end if
         trailingFull = inReal(trailingIdxFull)
         trailingIdxFull = trailingIdxFull + 1
         fullOut = periodSumFull / dividerFull
         barsUntilAnchorHalf = barsUntilAnchorHalf - 1
         if (barsUntilAnchorHalf <= 0) then
            barsUntilAnchorHalf = 6 * halfPeriod
            periodSubHalf = 0.0_dp
            periodSumHalf = 0.0_dp
            rw = 1.0_dp
            do jHalf = (today - lookbackHalf), today
               tempReal2 = inReal(jHalf)
               periodSubHalf = periodSubHalf + tempReal2
               periodSumHalf = periodSumHalf + (tempReal2 * rw)
               rw = rw + 1
            end do
         else
            periodSumHalf = periodSumHalf - (periodSubHalf - (tempReal * weightHalf))
            periodSubHalf = periodSubHalf + (tempReal - trailingHalf)
         end if
         trailingHalf = inReal(trailingIdxHalf)
         trailingIdxHalf = trailingIdxHalf + 1
         halfOut = periodSumHalf / dividerHalf
         diffReal = (2.0_dp * halfOut) - fullOut
         dRing(dRing_Idx) = diffReal
         dRing_Idx = dRing_Idx + 1
         if (dRing_Idx > maxIdx_dRing) then
            dRing_Idx = 0
         end if
      end do
      periodSubSqrt = 0.0_dp
      periodSumSqrt = 0.0_dp
      barsUntilAnchorSqrt = 1
      trailingIdxFull = trailingIdxFull - 1
      trailingIdxHalf = trailingIdxHalf - 1
      subHalf = periodSubHalf
      today = startIdx
      do while (today <= endIdx)
         tempReal = inReal(today)
         tempReal2 = inReal(trailingIdxFull)
         trailingIdxFull = trailingIdxFull + 1
         barsUntilAnchorFull = barsUntilAnchorFull - 1
         if (.not. (.not. (barsUntilAnchorFull <= 0))) then
            barsUntilAnchorFull = 6 * optInTimePeriod
            periodSubFull = 0.0_dp
            periodSumFull = 0.0_dp
            rw = 1.0_dp
            do jFull = (today - lookbackFull), today
               tempReal2 = inReal(jFull)
               periodSubFull = periodSubFull + tempReal2
               periodSumFull = periodSumFull + (tempReal2 * rw)
               rw = rw + 1
            end do
         else
            periodSumFull = periodSumFull - (periodSubFull - (tempReal * weightFull))
            periodSubFull = periodSubFull + (tempReal - tempReal2)
         end if
         fullOut = periodSumFull / dividerFull
         tempReal2 = inReal(trailingIdxHalf)
         trailingIdxHalf = trailingIdxHalf + 1
         barsUntilAnchorHalf = barsUntilAnchorHalf - 1
         if (.not. (.not. (barsUntilAnchorHalf <= 0))) then
            barsUntilAnchorHalf = 6 * halfPeriod
            subHalf = 0.0_dp
            periodSumHalf = 0.0_dp
            rw = 1.0_dp
            do jHalf = (today - lookbackHalf), today
               tempReal2 = inReal(jHalf)
               subHalf = subHalf + tempReal2
               periodSumHalf = periodSumHalf + (tempReal2 * rw)
               rw = rw + 1
            end do
         else
            periodSumHalf = periodSumHalf - (subHalf - (tempReal * weightHalf))
            subHalf = subHalf + (tempReal - tempReal2)
         end if
         halfOut = periodSumHalf / dividerHalf
         diffReal = (2.0_dp * halfOut) - fullOut
         barsUntilAnchorSqrt = barsUntilAnchorSqrt - 1
         if (.not. (.not. (barsUntilAnchorSqrt <= 0))) then
            barsUntilAnchorSqrt = 6 * sqrtPeriod
            periodSubSqrt = 0.0_dp
            periodSumSqrt = 0.0_dp
            rw = 1.0_dp
            ringWalk = dRing_Idx
            do q = 1, ringSize - 1
               ringWalk = ringWalk + 1
               if (ringWalk >= ringSize) then
                  ringWalk = 0
               end if
               tempReal2 = dRing(ringWalk)
               periodSubSqrt = periodSubSqrt + tempReal2
               periodSumSqrt = periodSumSqrt + (tempReal2 * rw)
               rw = rw + 1
            end do
            periodSubSqrt = periodSubSqrt + diffReal
            periodSumSqrt = periodSumSqrt + (diffReal * weightSqrt)
         else
            periodSumSqrt = periodSumSqrt - (periodSubSqrt - (diffReal * weightSqrt))
            periodSubSqrt = periodSubSqrt + (diffReal - dRing(dRing_Idx))
         end if
         dRing(dRing_Idx) = diffReal
         dRing_Idx = dRing_Idx + 1
         if (dRing_Idx > maxIdx_dRing) then
            dRing_Idx = 0
         end if
         outReal(outIdx) = periodSumSqrt / dividerSqrt
         outIdx = outIdx + 1
         today = today + 1
         runLength = barsUntilAnchorFull
         if (barsUntilAnchorHalf < runLength) then
            runLength = barsUntilAnchorHalf
         end if
         if (barsUntilAnchorSqrt < runLength) then
            runLength = barsUntilAnchorSqrt
         end if
         runLength = runLength - 1
         if (runLength > ((endIdx + 1) - today)) then
            runLength = (endIdx + 1) - today
         end if
         barsUntilAnchorFull = barsUntilAnchorFull - runLength
         barsUntilAnchorHalf = barsUntilAnchorHalf - runLength
         barsUntilAnchorSqrt = barsUntilAnchorSqrt - runLength
         runEndIdx = today + runLength
         do while (today < runEndIdx)
            tempReal = inReal(today)
            today = today + 1
            periodSumFull = periodSumFull - (periodSubFull - (tempReal * weightFull))
            periodSubFull = periodSubFull + (tempReal - inReal(trailingIdxFull))
            trailingIdxFull = trailingIdxFull + 1
            fullOut = periodSumFull / dividerFull
            periodSumHalf = periodSumHalf - (subHalf - (tempReal * weightHalf))
            subHalf = subHalf + (tempReal - inReal(trailingIdxHalf))
            trailingIdxHalf = trailingIdxHalf + 1
            halfOut = periodSumHalf / dividerHalf
            diffReal = (2.0_dp * halfOut) - fullOut
            periodSumSqrt = periodSumSqrt - (periodSubSqrt - (diffReal * weightSqrt))
            periodSubSqrt = periodSubSqrt + (diffReal - dRing(dRing_Idx))
            dRing(dRing_Idx) = diffReal
            dRing_Idx = dRing_Idx + 1
            if (dRing_Idx > maxIdx_dRing) then
               dRing_Idx = 0
            end if
            outReal(outIdx) = periodSumSqrt / dividerSqrt
            outIdx = outIdx + 1
         end do
      end do
      if (allocated(dRing)) then
         if (allocated(dRing)) deallocate (dRing)
         if (allocated(dRing)) deallocate (dRing)
         allocate (dRing(0:(50) - 1))
      end if
   end if
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_HMA

end module ta_func_hma
