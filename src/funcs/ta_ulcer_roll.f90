!> Ulcer Index, rolling high (Volatility Indicators): TA-Lib's TA_ULCER_ROLL,
!> translated from its C source (src/ta_func/ta_ULCER_ROLL.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_ulcer_roll
use ta_common
use ta_defs
implicit none
private
public :: TA_ULCER_ROLL_Lookback, TA_ULCER_ROLL

contains

integer function TA_ULCER_ROLL_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = -1
      return
   end if
   ta_ret = 2 * (optInTimePeriod - 1)
   return
end function TA_ULCER_ROLL_Lookback

integer function TA_ULCER_ROLL(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: value
   real(dp) :: highest
   real(dp) :: tmp
   real(dp) :: drawdown
   real(dp) :: square
   real(dp) :: sumSq
   integer :: outIdx
   integer :: lookbackTotal
   integer :: today
   integer :: highestAge
   integer :: i
   integer :: j
   real(dp) :: local_sqDrawdown(0:30 - 1)
   real(dp), allocatable :: sqDrawdown(:)
   integer :: sqDrawdown_Idx
   integer :: maxIdx_sqDrawdown
   ta_ret = 0
   if (allocated(sqDrawdown)) deallocate (sqDrawdown)
   allocate (sqDrawdown(0:(30) - 1))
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
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = 2 * (optInTimePeriod - 1)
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
      ta_ret = TA_INTERNAL_ERROR + 553
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(sqDrawdown)) deallocate (sqDrawdown)
      allocate (sqDrawdown(0:optInTimePeriod - 1))
      if (.not. allocated(sqDrawdown)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(sqDrawdown)) deallocate (sqDrawdown)
      allocate (sqDrawdown(0:(30) - 1))
   end if
   maxIdx_sqDrawdown = optInTimePeriod - 1
   sqDrawdown_Idx = 0
   today = startIdx - (optInTimePeriod - 1)
   highestAge = optInTimePeriod - 1
   highest = 0.0_dp
   outIdx = 0
   do while (today <= endIdx)
      value = inReal(today)
      if (highestAge >= (optInTimePeriod - 1)) then
         highest = value
         highestAge = 0
         do i = 0, optInTimePeriod - 1
            tmp = inReal((today - i))
            if (tmp > highest) then
               highest = tmp
               highestAge = i
            end if
         end do
      else if (value >= highest) then
         highest = value
         highestAge = 0
      else
         highestAge = highestAge + 1
      end if
      square = 0.0_dp
      if (highest /= 0.0_dp) then
         drawdown = (100.0_dp * (value - highest)) / highest
         square = drawdown * drawdown
      end if
      if (today >= startIdx) then
         sumSq = 0.0_dp
         do j = (sqDrawdown_Idx + 1), optInTimePeriod - 1
            sumSq = sumSq + sqDrawdown(j)
         end do
         do j = 0, sqDrawdown_Idx - 1
            sumSq = sumSq + sqDrawdown(j)
         end do
         sumSq = sumSq + square
         outReal(outIdx) = sqrt((sumSq / optInTimePeriod))
         outIdx = outIdx + 1
      end if
      sqDrawdown(sqDrawdown_Idx) = square
      sqDrawdown_Idx = sqDrawdown_Idx + 1
      if (sqDrawdown_Idx > maxIdx_sqDrawdown) then
         sqDrawdown_Idx = 0
      end if
      today = today + 1
   end do
   if (allocated(sqDrawdown)) then
      if (allocated(sqDrawdown)) deallocate (sqDrawdown)
      if (allocated(sqDrawdown)) deallocate (sqDrawdown)
      allocate (sqDrawdown(0:(30) - 1))
   end if
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_ULCER_ROLL

end module ta_func_ulcer_roll
