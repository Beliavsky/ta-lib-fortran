!> Psychological Line (Momentum Indicators): TA-Lib's TA_PSY,
!> translated from its C source (src/ta_func/ta_PSY.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_psy
use ta_common
use ta_defs
implicit none
private
public :: TA_PSY_Lookback, TA_PSY

contains

integer function TA_PSY_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 12
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_PSY_Lookback

integer function TA_PSY(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: outIdx
   integer :: today
   integer :: trailingIdx
   integer :: lookbackTotal
   integer :: i
   integer :: count
   real(dp) :: period
   real(dp) :: tempReal
   real(dp) :: prevValue
   real(dp) :: trailingValue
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
      optInTimePeriod = 12
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_PSY_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   period = real(optInTimePeriod, dp)
   today = startIdx - lookbackTotal
   trailingIdx = today + 1
   prevValue = inReal(today)
   trailingValue = prevValue
   count = 0
   do i = 0, optInTimePeriod - 1
      today = today + 1
      tempReal = inReal(today)
      count = count + merge(1, 0, (tempReal > prevValue))
      prevValue = tempReal
   end do
   outIdx = 0
   outReal(outIdx) = (100.0_dp * real(count, dp)) / period
   outIdx = outIdx + 1
   today = today + 1
   do while (today <= endIdx)
      tempReal = inReal(trailingIdx)
      count = count - merge(1, 0, (tempReal > trailingValue))
      trailingValue = tempReal
      trailingIdx = trailingIdx + 1
      tempReal = inReal(today)
      count = count + merge(1, 0, (tempReal > prevValue))
      prevValue = tempReal
      outReal(outIdx) = (100.0_dp * real(count, dp)) / period
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_PSY

end module ta_func_psy
