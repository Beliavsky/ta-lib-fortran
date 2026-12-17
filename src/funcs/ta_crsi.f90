!> Connors Relative Strength Index (Momentum Indicators): TA-Lib's TA_CRSI,
!> translated from its C source (src/ta_func/ta_CRSI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_crsi
use ta_common
use ta_defs
use ta_func_percentrank
use ta_func_rocp
use ta_func_rsi
implicit none
private
public :: TA_CRSI_Lookback, TA_CRSI

contains

integer function TA_CRSI_Lookback(optInTimePeriod, optInStreakPeriod, optInRankPeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   integer, value :: optInStreakPeriod
   integer, value :: optInRankPeriod
   integer :: retValue
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 3
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInStreakPeriod == TA_INTEGER_DEFAULT) then
      optInStreakPeriod = 2
   else if ((optInStreakPeriod < 2) .or. (optInStreakPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInRankPeriod == TA_INTEGER_DEFAULT) then
      optInRankPeriod = 100
   else if ((optInRankPeriod < 2) .or. (optInRankPeriod > 10000)) then
      ta_ret = -1
      return
   end if
   retValue = TA_RSI_Lookback(optInTimePeriod)
   retValue = merge(retValue, (TA_RSI_Lookback(optInStreakPeriod) + 1), (retValue > (TA_RSI_Lookback(optInStreakPeriod) + 1)))
   retValue = merge(retValue, (TA_PERCENTRANK_Lookback(optInRankPeriod) + TA_ROCP_Lookback(1)), (retValue >  &
      (TA_PERCENTRANK_Lookback(optInRankPeriod) + TA_ROCP_Lookback(1))))
   ta_ret = retValue
   return
end function TA_CRSI_Lookback

integer function TA_CRSI(startIdx, endIdx, inReal, optInTimePeriod, optInStreakPeriod, optInRankPeriod, outBegIdx, outNBElement,  &
   outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, value :: optInStreakPeriod
   integer, value :: optInRankPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp), allocatable :: tempRSI(:)
   real(dp), allocatable :: tempStreak(:)
   real(dp), allocatable :: tempStreakRSI(:)
   integer :: retCode
   integer :: lookbackTotal
   integer :: anchorIdx
   integer :: today
   integer :: outIdx
   integer :: i
   integer :: offsetRSI
   integer :: offsetStreak
   integer :: tempBegIdx
   integer :: rsiNb
   integer :: streakNb
   integer :: rocNb
   real(dp) :: prevClose
   real(dp) :: close
   real(dp) :: streak
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 3
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInStreakPeriod == TA_INTEGER_DEFAULT) then
      optInStreakPeriod = 2
   else if ((optInStreakPeriod < 2) .or. (optInStreakPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInRankPeriod == TA_INTEGER_DEFAULT) then
      optInRankPeriod = 100
   else if ((optInRankPeriod < 2) .or. (optInRankPeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_CRSI_Lookback(optInTimePeriod, optInStreakPeriod, optInRankPeriod)
   if (lookbackTotal > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   anchorIdx = startIdx - lookbackTotal
   if (allocated(tempStreak)) deallocate (tempStreak)
   allocate (tempStreak(0:(endIdx - anchorIdx) - 1))
   if (.not. allocated(tempStreak)) then
      ta_ret = TA_ALLOC_ERR
      return
   end if
   if (allocated(tempRSI)) deallocate (tempRSI)
   allocate (tempRSI(0:(((endIdx - anchorIdx) - TA_RSI_Lookback(optInTimePeriod)) + 1) - 1))
   if (.not. allocated(tempRSI)) then
      if (allocated(tempStreak)) deallocate (tempStreak)
      ta_ret = TA_ALLOC_ERR
      return
   end if
   if (allocated(tempStreakRSI)) deallocate (tempStreakRSI)
   allocate (tempStreakRSI(0:((endIdx - anchorIdx) - TA_RSI_Lookback(optInStreakPeriod)) - 1))
   if (.not. allocated(tempStreakRSI)) then
      if (allocated(tempStreak)) deallocate (tempStreak)
      if (allocated(tempRSI)) deallocate (tempRSI)
      ta_ret = TA_ALLOC_ERR
      return
   end if
   streak = 0.0_dp
   prevClose = inReal(anchorIdx)
   outIdx = 0
   today = anchorIdx + 1
   do while (today <= endIdx)
      close = inReal(today)
      if (close > prevClose) then
         streak = merge((streak + 1.0_dp), 1.0_dp, (streak > 0.0_dp))
      else if (close < prevClose) then
         streak = merge((streak - 1.0_dp), (-1.0_dp), (streak < 0.0_dp))
      else
         streak = 0.0_dp
      end if
      tempStreak(outIdx) = streak
      outIdx = outIdx + 1
      prevClose = close
      today = today + 1
   end do
   retCode = TA_RSI(0, (outIdx - 1), tempStreak, optInStreakPeriod, tempBegIdx, streakNb, tempStreakRSI)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempStreak)) deallocate (tempStreak)
      if (allocated(tempRSI)) deallocate (tempRSI)
      if (allocated(tempStreakRSI)) deallocate (tempStreakRSI)
      ta_ret = retCode
      return
   end if
   retCode = TA_RSI((anchorIdx + TA_RSI_Lookback(optInTimePeriod)), endIdx, inReal, optInTimePeriod, tempBegIdx, rsiNb, tempRSI)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempStreak)) deallocate (tempStreak)
      if (allocated(tempRSI)) deallocate (tempRSI)
      if (allocated(tempStreakRSI)) deallocate (tempStreakRSI)
      ta_ret = retCode
      return
   end if
   retCode = TA_ROCP((startIdx - optInRankPeriod), endIdx, inReal, 1, tempBegIdx, rocNb, tempStreak)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempStreak)) deallocate (tempStreak)
      if (allocated(tempRSI)) deallocate (tempRSI)
      if (allocated(tempStreakRSI)) deallocate (tempStreakRSI)
      ta_ret = retCode
      return
   end if
   retCode = TA_PERCENTRANK(0, (rocNb - 1), tempStreak, optInRankPeriod, outBegIdx, outNBElement, outReal)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempStreak)) deallocate (tempStreak)
      if (allocated(tempRSI)) deallocate (tempRSI)
      if (allocated(tempStreakRSI)) deallocate (tempStreakRSI)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   offsetRSI = rsiNb - outNBElement
   offsetStreak = streakNb - outNBElement
   do i = 0, outNBElement - 1
      outReal(i) = ((tempRSI((i + offsetRSI)) + tempStreakRSI((i + offsetStreak))) + outReal(i)) / 3.0_dp
   end do
   if (allocated(tempStreak)) deallocate (tempStreak)
   if (allocated(tempRSI)) deallocate (tempRSI)
   if (allocated(tempStreakRSI)) deallocate (tempStreakRSI)
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CRSI

end module ta_func_crsi
