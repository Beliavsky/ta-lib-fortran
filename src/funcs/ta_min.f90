!> Lowest value over a specified period (Math Operators): TA-Lib's TA_MIN,
!> translated from its C source (src/ta_func/ta_MIN.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_min
use ta_common
use ta_defs
implicit none
private
public :: TA_MIN_Lookback, TA_MIN

contains

integer function TA_MIN_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 30
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_MIN_Lookback

integer function TA_MIN(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: local_sufLowest(0:30 - 1)
   real(dp), allocatable :: sufLowest(:)
   real(dp) :: local_preLowest(0:30 - 1)
   real(dp), allocatable :: preLowest(:)
   real(dp) :: lowest
   real(dp) :: tmp
   integer :: outIdx
   integer :: nbInitialElementNeeded
   integer :: trailingIdx
   integer :: today
   integer :: i
   integer :: blockStart
   integer :: nAvail
   integer :: m
   ta_ret = 0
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
      optInTimePeriod = 30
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
      ta_ret = TA_INTERNAL_ERROR + 363
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(sufLowest)) deallocate (sufLowest)
      allocate (sufLowest(0:optInTimePeriod - 1))
      if (.not. allocated(sufLowest)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(sufLowest)) deallocate (sufLowest)
      allocate (sufLowest(0:(30) - 1))
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 364
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(preLowest)) deallocate (preLowest)
      allocate (preLowest(0:optInTimePeriod - 1))
      if (.not. allocated(preLowest)) then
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
      lowest = inReal(i)
      sufLowest((optInTimePeriod - 1)) = lowest
      do while (i > blockStart)
         i = i - 1
         tmp = inReal(i)
         if (tmp < lowest) then
            lowest = tmp
         end if
         sufLowest((i - blockStart)) = lowest
      end do
      lowest = sufLowest(0)
      outReal(outIdx) = lowest
      outIdx = outIdx + 1
      trailingIdx = trailingIdx + 1
      today = today + 1
      if (today > endIdx) then
         blockStart = blockStart + optInTimePeriod
      else
         nAvail = (endIdx - (blockStart + optInTimePeriod)) + 1
         if (nAvail > (optInTimePeriod - 1)) then
            nAvail = optInTimePeriod - 1
         end if
         lowest = inReal((blockStart + optInTimePeriod))
         preLowest(0) = lowest
         i = 1
         do while (i < nAvail)
            tmp = inReal(((blockStart + optInTimePeriod) + i))
            if (tmp < lowest) then
               lowest = tmp
            end if
            preLowest(i) = lowest
            i = i + 1
         end do
         m = 1
         do while (m <= nAvail)
            lowest = sufLowest(m)
            if (preLowest((m - 1)) < lowest) then
               lowest = preLowest((m - 1))
            end if
            outReal(outIdx) = lowest
            outIdx = outIdx + 1
            m = m + 1
         end do
         trailingIdx = trailingIdx + nAvail
         today = today + nAvail
         blockStart = blockStart + optInTimePeriod
      end if
   end do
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
end function TA_MIN

end module ta_func_min
