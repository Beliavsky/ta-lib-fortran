!> Fractal Adaptive Moving Average (Overlap Studies): TA-Lib's TA_FRAMA,
!> translated from its C source (src/ta_func/ta_FRAMA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_frama
use ta_common
use ta_defs
implicit none
private
public :: TA_FRAMA_Lookback, TA_FRAMA

contains

integer function TA_FRAMA_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   integer :: root
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 16
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   root = int(sqrt(real(optInTimePeriod, dp)))
   if (mod(optInTimePeriod, 2) /= 0) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_FRAMA), merge(merge((((9 * (4 + 4)) * (root + 2)) / 2), &
      (99 * 10), ((((9 * (4 + 4)) * (root + 2)) / 2) < (99 * 10))), merge((((9 * (8 + 4)) * (root + 2)) / 2), (99 * 19), ((((9 *  &
      (8 + 4)) * (root + 2)) / 2) < (99 * 19))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_FRAMA) == (100000000 + 4))),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_FRAMA) <= 100000000))
   return
end function TA_FRAMA_Lookback

integer function TA_FRAMA(startIdx, endIdx, inHigh, inLow, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: expScale
   real(dp) :: local_slot_sufHigh(0:32 - 1)
   real(dp), allocatable :: slot_sufHigh(:)
   real(dp) :: local_slot_sufLow(0:32 - 1)
   real(dp), allocatable :: slot_sufLow(:)
   real(dp) :: local_slot_oldHigh(0:32 - 1)
   real(dp), allocatable :: slot_oldHigh(:)
   real(dp) :: local_slot_oldLow(0:32 - 1)
   real(dp), allocatable :: slot_oldLow(:)
   integer :: slot_Idx
   integer :: maxIdx_slot
   real(dp) :: tmpHigh
   real(dp) :: tmpLow
   real(dp) :: preHigh
   real(dp) :: preLow
   real(dp) :: hi1
   real(dp) :: lo1
   real(dp) :: hi2
   real(dp) :: lo2
   real(dp) :: r1
   real(dp) :: r2
   real(dp) :: r
   real(dp) :: price
   real(dp) :: alpha
   real(dp) :: prevFRAMA
   integer :: i
   integer :: today
   integer :: outIdx
   integer :: lookbackTotal
   integer :: half
   integer :: lastSlot
   integer :: seedIdx
   ta_ret = 0
   if (allocated(slot_sufHigh)) deallocate (slot_sufHigh)
   allocate (slot_sufHigh(0:(32) - 1))
   if (allocated(slot_sufLow)) deallocate (slot_sufLow)
   allocate (slot_sufLow(0:(32) - 1))
   if (allocated(slot_oldHigh)) deallocate (slot_oldHigh)
   allocate (slot_oldHigh(0:(32) - 1))
   if (allocated(slot_oldLow)) deallocate (slot_oldLow)
   allocate (slot_oldLow(0:(32) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 16
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   expScale = (-4.6_dp) / 0.6931471805599453_dp
   if (mod(optInTimePeriod, 2) /= 0) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_FRAMA_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   half = optInTimePeriod / 2
   lastSlot = half - 1
   if (half < 1) then
      ta_ret = TA_INTERNAL_ERROR + 438
      return
   end if
   if (half > ((32))) then
      if (allocated(slot_sufHigh)) deallocate (slot_sufHigh)
      allocate (slot_sufHigh(0:half - 1))
      if (.not. allocated(slot_sufHigh)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
      if (allocated(slot_sufLow)) deallocate (slot_sufLow)
      allocate (slot_sufLow(0:half - 1))
      if (.not. allocated(slot_sufLow)) then
         if (allocated(slot_sufHigh)) deallocate (slot_sufHigh)
         ta_ret = TA_ALLOC_ERR
         return
      end if
      if (allocated(slot_oldHigh)) deallocate (slot_oldHigh)
      allocate (slot_oldHigh(0:half - 1))
      if (.not. allocated(slot_oldHigh)) then
         if (allocated(slot_sufHigh)) deallocate (slot_sufHigh)
         if (allocated(slot_sufLow)) deallocate (slot_sufLow)
         ta_ret = TA_ALLOC_ERR
         return
      end if
      if (allocated(slot_oldLow)) deallocate (slot_oldLow)
      allocate (slot_oldLow(0:half - 1))
      if (.not. allocated(slot_oldLow)) then
         if (allocated(slot_sufHigh)) deallocate (slot_sufHigh)
         if (allocated(slot_sufLow)) deallocate (slot_sufLow)
         if (allocated(slot_oldHigh)) deallocate (slot_oldHigh)
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(slot_sufHigh)) deallocate (slot_sufHigh)
      allocate (slot_sufHigh(0:(32) - 1))
      if (allocated(slot_sufLow)) deallocate (slot_sufLow)
      allocate (slot_sufLow(0:(32) - 1))
      if (allocated(slot_oldHigh)) deallocate (slot_oldHigh)
      allocate (slot_oldHigh(0:(32) - 1))
      if (allocated(slot_oldLow)) deallocate (slot_oldLow)
      allocate (slot_oldLow(0:(32) - 1))
   end if
   maxIdx_slot = half - 1
   slot_Idx = 0
   today = (startIdx - lookbackTotal) + 1
   seedIdx = (startIdx - (lookbackTotal - optInTimePeriod)) - 1
   i = 0
   do while (i < half)
      slot_sufHigh(i) = inHigh(today)
      slot_sufLow(i) = inLow(today)
      slot_oldHigh(i) = inHigh(today)
      slot_oldLow(i) = inLow(today)
      i = i + 1
   end do
   preHigh = 0.0_dp
   preLow = 0.0_dp
   do while (today <= seedIdx)
      tmpHigh = inHigh(today)
      tmpLow = inLow(today)
      if (slot_Idx == 0) then
         preHigh = tmpHigh
         preLow = tmpLow
      else
         if (tmpHigh > preHigh) then
            preHigh = tmpHigh
         end if
         if (tmpLow < preLow) then
            preLow = tmpLow
         end if
      end if
      if (slot_Idx == lastSlot) then
         hi1 = preHigh
         lo1 = preLow
      else
         hi1 = slot_sufHigh((slot_Idx + 1))
         if (preHigh > hi1) then
            hi1 = preHigh
         end if
         lo1 = slot_sufLow((slot_Idx + 1))
         if (preLow < lo1) then
            lo1 = preLow
         end if
      end if
      slot_oldHigh(slot_Idx) = hi1
      slot_oldLow(slot_Idx) = lo1
      slot_sufHigh(slot_Idx) = tmpHigh
      slot_sufLow(slot_Idx) = tmpLow
      if (slot_Idx == lastSlot) then
         i = lastSlot
         do while (i > 0)
            i = i - 1
            if (slot_sufHigh((i + 1)) > slot_sufHigh(i)) then
               slot_sufHigh(i) = slot_sufHigh((i + 1))
            end if
            if (slot_sufLow((i + 1)) < slot_sufLow(i)) then
               slot_sufLow(i) = slot_sufLow((i + 1))
            end if
         end do
      end if
      slot_Idx = slot_Idx + 1
      if (slot_Idx > maxIdx_slot) then
         slot_Idx = 0
      end if
      today = today + 1
   end do
   prevFRAMA = (inHigh(seedIdx) + inLow(seedIdx)) / 2.0_dp
   outIdx = 0
   do while (today <= endIdx)
      tmpHigh = inHigh(today)
      tmpLow = inLow(today)
      price = (tmpHigh + tmpLow) / 2.0_dp
      if (slot_Idx == 0) then
         preHigh = tmpHigh
         preLow = tmpLow
      else
         if (tmpHigh > preHigh) then
            preHigh = tmpHigh
         end if
         if (tmpLow < preLow) then
            preLow = tmpLow
         end if
      end if
      if (slot_Idx == lastSlot) then
         hi1 = preHigh
         lo1 = preLow
      else
         hi1 = slot_sufHigh((slot_Idx + 1))
         if (preHigh > hi1) then
            hi1 = preHigh
         end if
         lo1 = slot_sufLow((slot_Idx + 1))
         if (preLow < lo1) then
            lo1 = preLow
         end if
      end if
      hi2 = slot_oldHigh(slot_Idx)
      lo2 = slot_oldLow(slot_Idx)
      r1 = hi1 - lo1
      r2 = hi2 - lo2
      r = merge(hi1, hi2, (hi1 > hi2)) - merge(lo1, lo2, (lo1 < lo2))
      if (((r1 > 0.0_dp) .and. (r2 > 0.0_dp)) .and. ((r1 + r2) > r)) then
         alpha = exp((expScale * log(((r1 + r2) / r))))
         prevFRAMA = ieee_fma((1.0_dp - alpha), prevFRAMA, (alpha * price))
      else
         prevFRAMA = price
      end if
      if (today >= startIdx) then
         outReal(outIdx) = prevFRAMA
         outIdx = outIdx + 1
      end if
      slot_oldHigh(slot_Idx) = hi1
      slot_oldLow(slot_Idx) = lo1
      slot_sufHigh(slot_Idx) = tmpHigh
      slot_sufLow(slot_Idx) = tmpLow
      if (slot_Idx == lastSlot) then
         i = lastSlot
         do while (i > 0)
            i = i - 1
            if (slot_sufHigh((i + 1)) > slot_sufHigh(i)) then
               slot_sufHigh(i) = slot_sufHigh((i + 1))
            end if
            if (slot_sufLow((i + 1)) < slot_sufLow(i)) then
               slot_sufLow(i) = slot_sufLow((i + 1))
            end if
         end do
      end if
      slot_Idx = slot_Idx + 1
      if (slot_Idx > maxIdx_slot) then
         slot_Idx = 0
      end if
      today = today + 1
   end do
   if (allocated(slot_sufHigh)) then
      if (allocated(slot_sufHigh)) deallocate (slot_sufHigh)
      if (allocated(slot_sufHigh)) deallocate (slot_sufHigh)
      allocate (slot_sufHigh(0:(32) - 1))
   end if
   if (allocated(slot_sufLow)) then
      if (allocated(slot_sufLow)) deallocate (slot_sufLow)
      if (allocated(slot_sufLow)) deallocate (slot_sufLow)
      allocate (slot_sufLow(0:(32) - 1))
   end if
   if (allocated(slot_oldHigh)) then
      if (allocated(slot_oldHigh)) deallocate (slot_oldHigh)
      if (allocated(slot_oldHigh)) deallocate (slot_oldHigh)
      allocate (slot_oldHigh(0:(32) - 1))
   end if
   if (allocated(slot_oldLow)) then
      if (allocated(slot_oldLow)) deallocate (slot_oldLow)
      if (allocated(slot_oldLow)) deallocate (slot_oldLow)
      allocate (slot_oldLow(0:(32) - 1))
   end if
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_FRAMA

end module ta_func_frama
