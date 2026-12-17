!> Williams' %R (Momentum Indicators): TA-Lib's TA_WILLR,
!> translated from its C source (src/ta_func/ta_WILLR.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_willr
use ta_common
use ta_defs
implicit none
private
public :: TA_WILLR_Lookback, TA_WILLR

contains

integer function TA_WILLR_Lookback(optInTimePeriod) result(ta_ret)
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
end function TA_WILLR_Lookback

integer function TA_WILLR(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, outBegIdx, outNBElement, outReal)  &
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
   real(dp) :: local_sufHighest(0:30 - 1)
   real(dp), allocatable :: sufHighest(:)
   real(dp) :: local_preHighest(0:30 - 1)
   real(dp), allocatable :: preHighest(:)
   real(dp) :: local_sufLowest(0:30 - 1)
   real(dp), allocatable :: sufLowest(:)
   real(dp) :: local_preLowest(0:30 - 1)
   real(dp), allocatable :: preLowest(:)
   real(dp) :: lowest
   real(dp) :: highest
   real(dp) :: tmp
   real(dp) :: tempReal
   integer :: outIdx
   integer :: nbInitialElementNeeded
   integer :: trailingIdx
   integer :: today
   integer :: i
   integer :: blockStart
   integer :: nAvail
   integer :: m
   integer :: blockNext
   ta_ret = 0
   if (allocated(sufHighest)) deallocate (sufHighest)
   allocate (sufHighest(0:(30) - 1))
   if (allocated(preHighest)) deallocate (preHighest)
   allocate (preHighest(0:(30) - 1))
   if (allocated(sufLowest)) deallocate (sufLowest)
   allocate (sufLowest(0:(30) - 1))
   if (allocated(preLowest)) deallocate (preLowest)
   allocate (preLowest(0:(30) - 1))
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
   nbInitialElementNeeded = optInTimePeriod - 1
   if (startIdx < nbInitialElementNeeded) then
      startIdx = nbInitialElementNeeded
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   today = startIdx
   trailingIdx = startIdx - nbInitialElementNeeded
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 396
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(sufHighest)) deallocate (sufHighest)
      allocate (sufHighest(0:optInTimePeriod - 1))
      if (.not. allocated(sufHighest)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(sufHighest)) deallocate (sufHighest)
      allocate (sufHighest(0:(30) - 1))
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 397
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(preHighest)) deallocate (preHighest)
      allocate (preHighest(0:optInTimePeriod - 1))
      if (.not. allocated(preHighest)) then
         if (allocated(sufHighest)) then
            if (allocated(sufHighest)) deallocate (sufHighest)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(preHighest)) deallocate (preHighest)
      allocate (preHighest(0:(30) - 1))
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 398
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(sufLowest)) deallocate (sufLowest)
      allocate (sufLowest(0:optInTimePeriod - 1))
      if (.not. allocated(sufLowest)) then
         if (allocated(sufHighest)) then
            if (allocated(sufHighest)) deallocate (sufHighest)
         end if
         if (allocated(preHighest)) then
            if (allocated(preHighest)) deallocate (preHighest)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(sufLowest)) deallocate (sufLowest)
      allocate (sufLowest(0:(30) - 1))
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 399
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(preLowest)) deallocate (preLowest)
      allocate (preLowest(0:optInTimePeriod - 1))
      if (.not. allocated(preLowest)) then
         if (allocated(sufHighest)) then
            if (allocated(sufHighest)) deallocate (sufHighest)
         end if
         if (allocated(preHighest)) then
            if (allocated(preHighest)) deallocate (preHighest)
         end if
         if (allocated(sufLowest)) then
            if (allocated(sufLowest)) deallocate (sufLowest)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(preLowest)) deallocate (preLowest)
      allocate (preLowest(0:(30) - 1))
   end if
   blockStart = trailingIdx
   do while (today <= endIdx)
      i = (blockStart + optInTimePeriod) - 1
      highest = inHigh(i)
      lowest = inLow(i)
      sufHighest((optInTimePeriod - 1)) = highest
      sufLowest((optInTimePeriod - 1)) = lowest
      do while (i > blockStart)
         i = i - 1
         tmp = inHigh(i)
         if (tmp > highest) then
            highest = tmp
         end if
         tmp = inLow(i)
         if (tmp < lowest) then
            lowest = tmp
         end if
         sufHighest((i - blockStart)) = highest
         sufLowest((i - blockStart)) = lowest
      end do
      highest = sufHighest(0)
      lowest = sufLowest(0)
      if (.not. (abs((highest - lowest)) <= (0.00000000000001_dp * (abs(highest) + abs(lowest))))) then
         tempReal = ((highest - inClose(today)) / (highest - lowest)) * (-100.0_dp)
         if (tempReal > 0.0_dp) then
            tempReal = 0.0_dp
         else if (tempReal < (-100.0_dp)) then
            tempReal = -100.0_dp
         end if
         outReal(outIdx) = tempReal
         outIdx = outIdx + 1
      else
         outReal(outIdx) = 0.0_dp
         outIdx = outIdx + 1
      end if
      trailingIdx = trailingIdx + 1
      today = today + 1
      if (today > endIdx) then
         blockStart = blockStart + optInTimePeriod
      else
         blockNext = blockStart + optInTimePeriod
         nAvail = (endIdx - blockNext) + 1
         if (nAvail > (optInTimePeriod - 1)) then
            nAvail = optInTimePeriod - 1
         end if
         highest = inHigh(blockNext)
         lowest = inLow(blockNext)
         preHighest(0) = highest
         preLowest(0) = lowest
         i = 1
         do while (i < nAvail)
            tmp = inHigh((blockNext + i))
            if (tmp > highest) then
               highest = tmp
            end if
            tmp = inLow((blockNext + i))
            if (tmp < lowest) then
               lowest = tmp
            end if
            preHighest(i) = highest
            preLowest(i) = lowest
            i = i + 1
         end do
         m = 1
         do while (m <= nAvail)
            highest = sufHighest(m)
            if (preHighest((m - 1)) > highest) then
               highest = preHighest((m - 1))
            end if
            lowest = sufLowest(m)
            if (preLowest((m - 1)) < lowest) then
               lowest = preLowest((m - 1))
            end if
            if (.not. (abs((highest - lowest)) <= (0.00000000000001_dp * (abs(highest) + abs(lowest))))) then
               tempReal = ((highest - inClose(((today + m) - 1))) / (highest - lowest)) * (-100.0_dp)
               if (tempReal > 0.0_dp) then
                  tempReal = 0.0_dp
               else if (tempReal < (-100.0_dp)) then
                  tempReal = -100.0_dp
               end if
               outReal(outIdx) = tempReal
               outIdx = outIdx + 1
            else
               outReal(outIdx) = 0.0_dp
               outIdx = outIdx + 1
            end if
            m = m + 1
         end do
         trailingIdx = trailingIdx + nAvail
         today = today + nAvail
         blockStart = blockStart + optInTimePeriod
      end if
   end do
   if (allocated(sufHighest)) then
      if (allocated(sufHighest)) deallocate (sufHighest)
      if (allocated(sufHighest)) deallocate (sufHighest)
      allocate (sufHighest(0:(30) - 1))
   end if
   if (allocated(preHighest)) then
      if (allocated(preHighest)) deallocate (preHighest)
      if (allocated(preHighest)) deallocate (preHighest)
      allocate (preHighest(0:(30) - 1))
   end if
   if (allocated(sufLowest)) then
      if (allocated(sufLowest)) deallocate (sufLowest)
      if (allocated(sufLowest)) deallocate (sufLowest)
      allocate (sufLowest(0:(30) - 1))
   end if
   if (allocated(preLowest)) then
      if (allocated(preLowest)) deallocate (preLowest)
      if (allocated(preLowest)) deallocate (preLowest)
      allocate (preLowest(0:(30) - 1))
   end if
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_WILLR

end module ta_func_willr
