!> Rolling Median (Statistic Functions): TA-Lib's TA_MEDIAN,
!> translated from its C source (src/ta_func/ta_MEDIAN.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_median
use ta_common
use ta_defs
implicit none
private
public :: TA_MEDIAN_Lookback, TA_MEDIAN

contains

integer function TA_MEDIAN_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 30
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_MEDIAN_Lookback

integer function TA_MEDIAN(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: newValue
   real(dp) :: oldValue
   real(dp) :: result
   real(dp) :: lower
   real(dp) :: upper
   integer :: lookbackTotal
   integer :: outIdx
   integer :: i
   integer :: j
   integer :: pos
   integer :: nbSorted
   integer :: lowerIdx
   integer :: upperIdx
   integer :: lo
   integer :: hi
   integer :: mid
   real(dp) :: local_ring(0:30 - 1)
   real(dp), allocatable :: ring(:)
   integer :: ring_Idx
   integer :: maxIdx_ring
   real(dp) :: local_sorted(0:30 - 1)
   real(dp), allocatable :: sorted(:)
   ta_ret = 0
   if (allocated(ring)) deallocate (ring)
   allocate (ring(0:(30) - 1))
   if (allocated(sorted)) deallocate (sorted)
   allocate (sorted(0:(30) - 1))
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
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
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
      ta_ret = TA_INTERNAL_ERROR + 431
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(ring)) deallocate (ring)
      allocate (ring(0:optInTimePeriod - 1))
      if (.not. allocated(ring)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(ring)) deallocate (ring)
      allocate (ring(0:(30) - 1))
   end if
   maxIdx_ring = optInTimePeriod - 1
   ring_Idx = 0
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 432
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(sorted)) deallocate (sorted)
      allocate (sorted(0:optInTimePeriod - 1))
      if (.not. allocated(sorted)) then
         if (allocated(ring)) then
            if (allocated(ring)) deallocate (ring)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(sorted)) deallocate (sorted)
      allocate (sorted(0:(30) - 1))
   end if
   sorted(lookbackTotal) = 0.0_dp
   lowerIdx = (optInTimePeriod - 1) / 2
   upperIdx = optInTimePeriod / 2
   nbSorted = 0
   i = startIdx - lookbackTotal
   do while (i < startIdx)
      newValue = inReal(i)
      if (lookbackTotal < 128) then
         j = nbSorted
         do while ((j > 0) .and. (sorted((j - 1)) > newValue))
            sorted(j) = sorted((j - 1))
            j = j - 1
         end do
      else
         lo = 0
         hi = nbSorted
         do while (lo < hi)
            mid = (lo + hi) / 2
            if (sorted(mid) <= newValue) then
               lo = mid + 1
            else
               hi = mid
            end if
         end do
         j = nbSorted
         do while (j > lo)
            sorted(j) = sorted((j - 1))
            j = j - 1
         end do
      end if
      sorted(j) = newValue
      nbSorted = nbSorted + 1
      ring(ring_Idx) = newValue
      i = i + 1
      ring_Idx = ring_Idx + 1
      if (ring_Idx > maxIdx_ring) then
         ring_Idx = 0
      end if
   end do
   outIdx = 0
   do
      newValue = inReal(i)
      if (lookbackTotal < 128) then
         pos = 0
         do while ((pos < lookbackTotal) .and. (sorted(pos) <= newValue))
            pos = pos + 1
         end do
      else
         lo = 0
         hi = lookbackTotal
         do while (lo < hi)
            mid = (lo + hi) / 2
            if (sorted(mid) <= newValue) then
               lo = mid + 1
            else
               hi = mid
            end if
         end do
         pos = lo
      end if
      if (lowerIdx < pos) then
         lower = sorted(lowerIdx)
      else if (lowerIdx == pos) then
         lower = newValue
      else
         lower = sorted((lowerIdx - 1))
      end if
      if (upperIdx < pos) then
         upper = sorted(upperIdx)
      else if (upperIdx == pos) then
         upper = newValue
      else
         upper = sorted((upperIdx - 1))
      end if
      if (lowerIdx == upperIdx) then
         result = lower
      else
         result = (lower + upper) / 2.0_dp
      end if
      outReal(outIdx) = result
      outIdx = outIdx + 1
      ring(ring_Idx) = newValue
      ring_Idx = ring_Idx + 1
      if (ring_Idx > maxIdx_ring) then
         ring_Idx = 0
      end if
      oldValue = ring(ring_Idx)
      if (lookbackTotal < 128) then
         j = 0
         do while ((j < lookbackTotal) .and. (sorted(j) < oldValue))
            j = j + 1
         end do
      else
         lo = 0
         hi = lookbackTotal
         do while (lo < hi)
            mid = (lo + hi) / 2
            if (sorted(mid) < oldValue) then
               lo = mid + 1
            else
               hi = mid
            end if
         end do
         j = lo
      end if
      if (j < pos) then
         do while (j < (pos - 1))
            sorted(j) = sorted((j + 1))
            j = j + 1
         end do
         sorted((pos - 1)) = newValue
      else
         do while (j > pos)
            sorted(j) = sorted((j - 1))
            j = j - 1
         end do
         sorted(pos) = newValue
      end if
      i = i + 1
      if (.not. (i <= endIdx)) exit
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   if (allocated(ring)) then
      if (allocated(ring)) deallocate (ring)
      if (allocated(ring)) deallocate (ring)
      allocate (ring(0:(30) - 1))
   end if
   if (allocated(sorted)) then
      if (allocated(sorted)) deallocate (sorted)
      if (allocated(sorted)) deallocate (sorted)
      allocate (sorted(0:(30) - 1))
   end if
   ta_ret = TA_SUCCESS
   return
end function TA_MEDIAN

end module ta_func_median
