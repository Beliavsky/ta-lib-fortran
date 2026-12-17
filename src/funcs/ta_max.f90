!> Highest value over a specified period (Math Operators): TA-Lib's TA_MAX,
!> translated from its C source (src/ta_func/ta_MAX.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_max
use ta_common
use ta_defs
implicit none
private
public :: TA_MAX_Lookback, TA_MAX

contains

integer function TA_MAX_Lookback(optInTimePeriod) result(ta_ret)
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
end function TA_MAX_Lookback

integer function TA_MAX(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: local_sufHighest(0:30 - 1)
   real(dp), allocatable :: sufHighest(:)
   real(dp) :: local_preHighest(0:30 - 1)
   real(dp), allocatable :: preHighest(:)
   real(dp) :: highest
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
   if (allocated(sufHighest)) deallocate (sufHighest)
   allocate (sufHighest(0:(30) - 1))
   if (allocated(preHighest)) deallocate (preHighest)
   allocate (preHighest(0:(30) - 1))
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
      ta_ret = TA_INTERNAL_ERROR + 347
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
      ta_ret = TA_INTERNAL_ERROR + 348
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
   blockStart = trailingIdx
   do while (today <= endIdx)
      i = (blockStart + optInTimePeriod) - 1
      highest = inReal(i)
      sufHighest((optInTimePeriod - 1)) = highest
      do while (i > blockStart)
         i = i - 1
         tmp = inReal(i)
         if (tmp > highest) then
            highest = tmp
         end if
         sufHighest((i - blockStart)) = highest
      end do
      highest = sufHighest(0)
      outReal(outIdx) = highest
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
         highest = inReal((blockStart + optInTimePeriod))
         preHighest(0) = highest
         i = 1
         do while (i < nAvail)
            tmp = inReal(((blockStart + optInTimePeriod) + i))
            if (tmp > highest) then
               highest = tmp
            end if
            preHighest(i) = highest
            i = i + 1
         end do
         m = 1
         do while (m <= nAvail)
            highest = sufHighest(m)
            if (preHighest((m - 1)) > highest) then
               highest = preHighest((m - 1))
            end if
            outReal(outIdx) = highest
            outIdx = outIdx + 1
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
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MAX

end module ta_func_max
