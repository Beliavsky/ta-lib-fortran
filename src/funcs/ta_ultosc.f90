!> Ultimate Oscillator (Momentum Indicators): TA-Lib's TA_ULTOSC,
!> translated from its C source (src/ta_func/ta_ULTOSC.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_ultosc
use ta_common
use ta_defs
use ta_func_sma
implicit none
private
public :: TA_ULTOSC_Lookback, TA_ULTOSC

contains

integer function TA_ULTOSC_Lookback(optInTimePeriod1, optInTimePeriod2, optInTimePeriod3) result(ta_ret)
   integer, value :: optInTimePeriod1
   integer, value :: optInTimePeriod2
   integer, value :: optInTimePeriod3
   integer :: maxPeriod
   ta_ret = 0
   if (optInTimePeriod1 == TA_INTEGER_DEFAULT) then
      optInTimePeriod1 = 7
   else if ((optInTimePeriod1 < 1) .or. (optInTimePeriod1 > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInTimePeriod2 == TA_INTEGER_DEFAULT) then
      optInTimePeriod2 = 14
   else if ((optInTimePeriod2 < 1) .or. (optInTimePeriod2 > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInTimePeriod3 == TA_INTEGER_DEFAULT) then
      optInTimePeriod3 = 28
   else if ((optInTimePeriod3 < 1) .or. (optInTimePeriod3 > 100000)) then
      ta_ret = -1
      return
   end if
   maxPeriod = merge(merge(optInTimePeriod1, optInTimePeriod2, (optInTimePeriod1 > optInTimePeriod2)), optInTimePeriod3,  &
      (merge(optInTimePeriod1, optInTimePeriod2, (optInTimePeriod1 > optInTimePeriod2)) > optInTimePeriod3))
   ta_ret = TA_SMA_Lookback(maxPeriod) + 1
   return
end function TA_ULTOSC_Lookback

integer function TA_ULTOSC(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod1, optInTimePeriod2, optInTimePeriod3,  &
   outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod1
   integer, value :: optInTimePeriod2
   integer, value :: optInTimePeriod3
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: a1Total
   real(dp) :: b1Total
   real(dp) :: a2Total
   real(dp) :: b2Total
   real(dp) :: a3Total
   real(dp) :: b3Total
   real(dp) :: trueLow
   real(dp) :: trueRange
   real(dp) :: closeMinusTrueLow
   real(dp) :: tempDouble
   real(dp) :: output
   real(dp) :: tempHT
   real(dp) :: tempLT
   real(dp) :: tempCY
   real(dp) :: lowest
   integer :: lookbackTotal
   integer :: longestPeriod
   integer :: longestIndex
   integer :: i
   integer :: j
   integer :: today
   integer :: outIdx
   integer :: negSlot
   integer :: trailingPos1
   integer :: trailingPos2
   integer :: trailingPos3
   integer :: nullRun
   integer :: live
   integer :: usedFlag(0:3 - 1)
   integer :: periods(0:3 - 1)
   integer :: sortedPeriods(0:3 - 1)
   real(dp) :: local_term_closeMinusTrueLow(0:32 - 1)
   real(dp), allocatable :: term_closeMinusTrueLow(:)
   real(dp) :: local_term_trueRange(0:32 - 1)
   real(dp), allocatable :: term_trueRange(:)
   integer :: term_Idx
   integer :: maxIdx_term
   ta_ret = 0
   if (allocated(term_closeMinusTrueLow)) deallocate (term_closeMinusTrueLow)
   allocate (term_closeMinusTrueLow(0:(32) - 1))
   if (allocated(term_trueRange)) deallocate (term_trueRange)
   allocate (term_trueRange(0:(32) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInTimePeriod1 == TA_INTEGER_DEFAULT) then
      optInTimePeriod1 = 7
   else if ((optInTimePeriod1 < 1) .or. (optInTimePeriod1 > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInTimePeriod2 == TA_INTEGER_DEFAULT) then
      optInTimePeriod2 = 14
   else if ((optInTimePeriod2 < 1) .or. (optInTimePeriod2 > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInTimePeriod3 == TA_INTEGER_DEFAULT) then
      optInTimePeriod3 = 28
   else if ((optInTimePeriod3 < 1) .or. (optInTimePeriod3 > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   periods(0) = optInTimePeriod1
   periods(1) = optInTimePeriod2
   periods(2) = optInTimePeriod3
   usedFlag(0) = 0
   usedFlag(1) = 0
   usedFlag(2) = 0
   do i = 0, 3 - 1
      longestPeriod = 0
      longestIndex = 0
      do j = 0, 3 - 1
         if ((usedFlag(j) == 0) .and. (periods(j) > longestPeriod)) then
            longestPeriod = periods(j)
            longestIndex = j
         end if
      end do
      usedFlag(longestIndex) = 1
      sortedPeriods(i) = longestPeriod
   end do
   optInTimePeriod1 = sortedPeriods(2)
   optInTimePeriod2 = sortedPeriods(1)
   optInTimePeriod3 = sortedPeriods(0)
   lookbackTotal = TA_ULTOSC_Lookback(optInTimePeriod1, optInTimePeriod2, optInTimePeriod3)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInTimePeriod3 < 1) then
      ta_ret = TA_INTERNAL_ERROR + 392
      return
   end if
   if (optInTimePeriod3 > ((32))) then
      if (allocated(term_closeMinusTrueLow)) deallocate (term_closeMinusTrueLow)
      allocate (term_closeMinusTrueLow(0:optInTimePeriod3 - 1))
      if (.not. allocated(term_closeMinusTrueLow)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
      if (allocated(term_trueRange)) deallocate (term_trueRange)
      allocate (term_trueRange(0:optInTimePeriod3 - 1))
      if (.not. allocated(term_trueRange)) then
         if (allocated(term_closeMinusTrueLow)) deallocate (term_closeMinusTrueLow)
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(term_closeMinusTrueLow)) deallocate (term_closeMinusTrueLow)
      allocate (term_closeMinusTrueLow(0:(32) - 1))
      if (allocated(term_trueRange)) deallocate (term_trueRange)
      allocate (term_trueRange(0:(32) - 1))
   end if
   maxIdx_term = optInTimePeriod3 - 1
   term_Idx = 0
   a1Total = 0
   b1Total = 0
   a2Total = 0
   b2Total = 0
   a3Total = 0
   b3Total = 0
   nullRun = 0
   do i = ((startIdx - optInTimePeriod3) + 1), startIdx - 1
      tempLT = inLow(i)
      tempHT = inHigh(i)
      tempCY = inClose((i - 1))
      trueLow = merge(tempLT, tempCY, (tempLT < tempCY))
      closeMinusTrueLow = inClose(i) - trueLow
      trueRange = tempHT - tempLT
      tempDouble = abs((tempCY - tempHT))
      if (tempDouble > trueRange) then
         trueRange = tempDouble
      end if
      tempDouble = abs((tempCY - tempLT))
      if (tempDouble > trueRange) then
         trueRange = tempDouble
      end if
      term_closeMinusTrueLow(term_Idx) = closeMinusTrueLow
      term_trueRange(term_Idx) = trueRange
      term_Idx = term_Idx + 1
      if (term_Idx > maxIdx_term) then
         term_Idx = 0
      end if
      live = merge(0, 1, ((trueRange + abs(closeMinusTrueLow)) <= 0.0_dp))
      nullRun = iand((nullRun + 1), (live - 1))
      if (i >= ((startIdx - optInTimePeriod1) + 1)) then
         a1Total = a1Total + closeMinusTrueLow
         b1Total = b1Total + trueRange
      end if
      if (i >= ((startIdx - optInTimePeriod2) + 1)) then
         a2Total = a2Total + closeMinusTrueLow
         b2Total = b2Total + trueRange
      end if
      a3Total = a3Total + closeMinusTrueLow
      b3Total = b3Total + trueRange
   end do
   today = startIdx
   outIdx = 0
   trailingPos1 = ((term_Idx + optInTimePeriod3) - optInTimePeriod1) + 1
   if (trailingPos1 >= optInTimePeriod3) then
      trailingPos1 = trailingPos1 - optInTimePeriod3
   end if
   trailingPos2 = ((term_Idx + optInTimePeriod3) - optInTimePeriod2) + 1
   if (trailingPos2 >= optInTimePeriod3) then
      trailingPos2 = trailingPos2 - optInTimePeriod3
   end if
   trailingPos3 = term_Idx + 1
   if (trailingPos3 >= optInTimePeriod3) then
      trailingPos3 = 0
   end if
   negSlot = 0
   do while (today <= endIdx)
      tempLT = inLow(today)
      tempHT = inHigh(today)
      tempCY = inClose((today - 1))
      trueLow = merge(tempLT, tempCY, (tempLT < tempCY))
      closeMinusTrueLow = inClose(today) - trueLow
      trueRange = tempHT - tempLT
      tempDouble = abs((tempCY - tempHT))
      if (tempDouble > trueRange) then
         trueRange = tempDouble
      end if
      tempDouble = abs((tempCY - tempLT))
      if (tempDouble > trueRange) then
         trueRange = tempDouble
      end if
      term_closeMinusTrueLow(term_Idx) = closeMinusTrueLow
      term_trueRange(term_Idx) = trueRange
      live = merge(0, 1, ((trueRange + abs(closeMinusTrueLow)) <= 0.0_dp))
      nullRun = iand((nullRun + 1), (live - 1))
      if (.not. (.not. (nullRun >= optInTimePeriod3))) then
         nullRun = optInTimePeriod3
         a1Total = 0.0_dp
         b1Total = 0.0_dp
         a2Total = 0.0_dp
         b2Total = 0.0_dp
         a3Total = 0.0_dp
         b3Total = 0.0_dp
         output = 0.0_dp
      else
         a1Total = a1Total + closeMinusTrueLow
         a2Total = a2Total + closeMinusTrueLow
         a3Total = a3Total + closeMinusTrueLow
         b1Total = b1Total + trueRange
         b2Total = b2Total + trueRange
         b3Total = b3Total + trueRange
         if (.not. (.not. (nullRun >= optInTimePeriod1))) then
            a1Total = 0.0_dp
            b1Total = 0.0_dp
            if (nullRun >= optInTimePeriod2) then
               a2Total = 0.0_dp
               b2Total = 0.0_dp
            end if
         end if
         output = 0.0_dp
         if (b1Total > 0.0_dp) then
            output = output + (4.0_dp * (a1Total / b1Total))
         end if
         if (b2Total > 0.0_dp) then
            output = output + (2.0_dp * (a2Total / b2Total))
         end if
         if (b3Total > 0.0_dp) then
            output = output + (a3Total / b3Total)
         end if
         a1Total = a1Total - term_closeMinusTrueLow(trailingPos1)
         b1Total = b1Total - term_trueRange(trailingPos1)
         a2Total = a2Total - term_closeMinusTrueLow(trailingPos2)
         b2Total = b2Total - term_trueRange(trailingPos2)
         a3Total = a3Total - term_closeMinusTrueLow(trailingPos3)
         b3Total = b3Total - term_trueRange(trailingPos3)
      end if
      trailingPos1 = trailingPos1 + 1
      if (trailingPos1 >= optInTimePeriod3) then
         trailingPos1 = 0
      end if
      trailingPos2 = trailingPos2 + 1
      if (trailingPos2 >= optInTimePeriod3) then
         trailingPos2 = 0
      end if
      term_Idx = trailingPos3
      trailingPos3 = trailingPos3 + 1
      if (trailingPos3 >= optInTimePeriod3) then
         trailingPos3 = 0
      end if
      outReal(outIdx) = 100.0_dp * (output / 7.0_dp)
      lowest = merge(a1Total, a2Total, (a1Total < a2Total))
      lowest = merge(a3Total, lowest, (a3Total < lowest))
      if (.not. (.not. (lowest < 0.0_dp))) then
         if ((negSlot == term_Idx) .or. (term_closeMinusTrueLow(negSlot) >= 0.0_dp)) then
            a1Total = 0.0_dp
            b1Total = 0.0_dp
            a2Total = 0.0_dp
            b2Total = 0.0_dp
            a3Total = 0.0_dp
            b3Total = 0.0_dp
            do i = 1, optInTimePeriod3 - 1
               j = term_Idx + i
               if (j >= optInTimePeriod3) then
                  j = j - optInTimePeriod3
               end if
               if (i > (optInTimePeriod3 - optInTimePeriod1)) then
                  a1Total = a1Total + term_closeMinusTrueLow(j)
                  b1Total = b1Total + term_trueRange(j)
               end if
               if (i > (optInTimePeriod3 - optInTimePeriod2)) then
                  a2Total = a2Total + term_closeMinusTrueLow(j)
                  b2Total = b2Total + term_trueRange(j)
               end if
               a3Total = a3Total + term_closeMinusTrueLow(j)
               b3Total = b3Total + term_trueRange(j)
               if (term_closeMinusTrueLow(j) < 0.0_dp) then
                  negSlot = j
               end if
            end do
         end if
      end if
      outIdx = outIdx + 1
      today = today + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   if (allocated(term_closeMinusTrueLow)) then
      if (allocated(term_closeMinusTrueLow)) deallocate (term_closeMinusTrueLow)
      if (allocated(term_closeMinusTrueLow)) deallocate (term_closeMinusTrueLow)
      allocate (term_closeMinusTrueLow(0:(32) - 1))
   end if
   if (allocated(term_trueRange)) then
      if (allocated(term_trueRange)) deallocate (term_trueRange)
      if (allocated(term_trueRange)) deallocate (term_trueRange)
      allocate (term_trueRange(0:(32) - 1))
   end if
   ta_ret = TA_SUCCESS
   return
end function TA_ULTOSC

end module ta_func_ultosc
