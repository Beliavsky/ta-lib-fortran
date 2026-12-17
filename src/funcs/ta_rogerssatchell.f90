!> Rogers-Satchell Volatility (Volatility Indicators): TA-Lib's TA_ROGERSSATCHELL,
!> translated from its C source (src/ta_func/ta_ROGERSSATCHELL.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_rogerssatchell
use ta_common
use ta_defs
implicit none
private
public :: TA_ROGERSSATCHELL_Lookback, TA_ROGERSSATCHELL

contains

integer function TA_ROGERSSATCHELL_Lookback(optInTimePeriod, optInAnnualization) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInAnnualization
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInAnnualization == (-4e+37_dp)) then
      optInAnnualization = 252
   else if (.not. ((optInAnnualization >= 0e0_dp) .and. (optInAnnualization <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_ROGERSSATCHELL_Lookback

integer function TA_ROGERSSATCHELL(startIdx, endIdx, inOpen, inHigh, inLow, inClose, optInTimePeriod, optInAnnualization,  &
   outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inOpen(0:)
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInAnnualization
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: o
   real(dp) :: h
   real(dp) :: l
   real(dp) :: c
   real(dp) :: p1
   real(dp) :: p2
   real(dp) :: term
   real(dp) :: periodTotal
   real(dp) :: windowTotal
   real(dp) :: windowMagnitude
   real(dp) :: peakTotal
   real(dp) :: sqrtA
   integer :: i
   integer :: j
   integer :: outIdx
   integer :: nbInitialElementNeeded
   integer :: barsSinceRebuild
   real(dp) :: local_termRing(0:32 - 1)
   real(dp), allocatable :: termRing(:)
   integer :: termRing_Idx
   integer :: maxIdx_termRing
   ta_ret = 0
   if (allocated(termRing)) deallocate (termRing)
   allocate (termRing(0:(32) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInAnnualization == (-4e+37_dp)) then
      optInAnnualization = 252
   else if (.not. ((optInAnnualization >= 0e0_dp) .and. (optInAnnualization <= 3e+37_dp))) then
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
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 483
      return
   end if
   if (optInTimePeriod > ((32))) then
      if (allocated(termRing)) deallocate (termRing)
      allocate (termRing(0:optInTimePeriod - 1))
      if (.not. allocated(termRing)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(termRing)) deallocate (termRing)
      allocate (termRing(0:(32) - 1))
   end if
   maxIdx_termRing = optInTimePeriod - 1
   termRing_Idx = 0
   sqrtA = sqrt(optInAnnualization)
   periodTotal = 0.0_dp
   do j = (startIdx - nbInitialElementNeeded), startIdx - 1
      o = inOpen(j)
      h = inHigh(j)
      l = inLow(j)
      c = inClose(j)
      if ((((o > 0.0_dp) .and. (h > 0.0_dp)) .and. (l > 0.0_dp)) .and. (c > 0.0_dp)) then
         p1 = log((h / c)) * log((h / o))
         p2 = log((l / c)) * log((l / o))
         term = p1 + p2
      else
         term = 0.0_dp
      end if
      termRing(termRing_Idx) = term
      periodTotal = periodTotal + term
      termRing_Idx = termRing_Idx + 1
      if (termRing_Idx > maxIdx_termRing) then
         termRing_Idx = 0
      end if
   end do
   i = startIdx
   outIdx = 0
   barsSinceRebuild = 32 * optInTimePeriod
   peakTotal = abs(periodTotal)
   do
      o = inOpen(i)
      h = inHigh(i)
      l = inLow(i)
      c = inClose(i)
      if ((((o > 0.0_dp) .and. (h > 0.0_dp)) .and. (l > 0.0_dp)) .and. (c > 0.0_dp)) then
         p1 = log((h / c)) * log((h / o))
         p2 = log((l / c)) * log((l / o))
         term = p1 + p2
      else
         term = 0.0_dp
      end if
      termRing(termRing_Idx) = term
      periodTotal = periodTotal + term
      windowTotal = periodTotal
      windowMagnitude = abs(windowTotal)
      peakTotal = merge(windowMagnitude, peakTotal, (windowMagnitude > peakTotal))
      termRing_Idx = termRing_Idx + 1
      if (termRing_Idx > maxIdx_termRing) then
         termRing_Idx = 0
      end if
      periodTotal = periodTotal - termRing(termRing_Idx)
      barsSinceRebuild = barsSinceRebuild - 1
      if ((windowMagnitude < (0.000001_dp * peakTotal)) .or. (barsSinceRebuild <= 0)) then
         barsSinceRebuild = 32 * optInTimePeriod
         windowTotal = 0.0_dp
         do j = termRing_Idx, optInTimePeriod - 1
            windowTotal = windowTotal + termRing(j)
         end do
         do j = 0, termRing_Idx - 1
            windowTotal = windowTotal + termRing(j)
         end do
         peakTotal = abs(windowTotal)
         periodTotal = windowTotal
         periodTotal = periodTotal - termRing(termRing_Idx)
      end if
      if (windowTotal > 0.0_dp) then
         outReal(outIdx) = sqrtA * sqrt((windowTotal / real(optInTimePeriod, dp)))
      else
         outReal(outIdx) = 0.0_dp
      end if
      outIdx = outIdx + 1
      i = i + 1
      if (.not. (i <= endIdx)) exit
   end do
   if (allocated(termRing)) then
      if (allocated(termRing)) deallocate (termRing)
      if (allocated(termRing)) deallocate (termRing)
      allocate (termRing(0:(32) - 1))
   end if
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_ROGERSSATCHELL

end module ta_func_rogerssatchell
