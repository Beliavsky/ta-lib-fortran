!> Average Deviation (Price Transform): TA-Lib's TA_AVGDEV,
!> translated from its C source (src/ta_func/ta_AVGDEV.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_avgdev
use ta_common
use ta_defs
implicit none
private
public :: TA_AVGDEV_Lookback, TA_AVGDEV

contains

integer function TA_AVGDEV_Lookback(optInTimePeriod) result(ta_ret)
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
end function TA_AVGDEV_Lookback

integer function TA_AVGDEV(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: today
   integer :: outIdx
   integer :: lookback
   real(dp) :: todaySum
   real(dp) :: todayMean
   real(dp) :: todayDev
   integer :: i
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
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookback = optInTimePeriod - 1
   if (startIdx < lookback) then
      startIdx = lookback
   end if
   today = startIdx
   if (today > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outBegIdx = today
   outIdx = 0
   do while (today <= endIdx)
      todaySum = 0.0_dp
      do i = 0, optInTimePeriod - 1
         todaySum = todaySum + inReal((today - i))
      end do
      todayMean = todaySum / optInTimePeriod
      todayDev = 0.0_dp
      do i = 0, optInTimePeriod - 1
         todayDev = todayDev + abs((inReal((today - i)) - todayMean))
      end do
      outReal(outIdx) = todayDev / optInTimePeriod
      outIdx = outIdx + 1
      today = today + 1
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_AVGDEV

end module ta_func_avgdev
