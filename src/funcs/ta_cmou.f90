!> Chande Momentum Oscillator (Unsmoothed) (Momentum Indicators): TA-Lib's TA_CMOU,
!> translated from its C source (src/ta_func/ta_CMOU.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cmou
use ta_common
use ta_defs
implicit none
private
public :: TA_CMOU_Lookback, TA_CMOU

contains

integer function TA_CMOU_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_CMOU_Lookback

integer function TA_CMOU(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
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
   integer :: nullRun
   integer :: live
   real(dp) :: upSum
   real(dp) :: downSum
   real(dp) :: sum_2
   real(dp) :: diff
   real(dp) :: up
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
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_CMOU_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   today = startIdx - lookbackTotal
   trailingIdx = today + 1
   prevValue = inReal(today)
   trailingValue = prevValue
   upSum = 0.0_dp
   downSum = 0.0_dp
   nullRun = 0
   do i = 0, optInTimePeriod - 1
      today = today + 1
      tempReal = inReal(today)
      diff = tempReal - prevValue
      prevValue = tempReal
      up = (diff + abs(diff)) * 0.5_dp
      upSum = upSum + up
      downSum = downSum + (up - diff)
      live = merge(0, 1, (abs(diff) <= 0.0_dp))
      nullRun = iand((nullRun + 1), (live - 1))
   end do
   outIdx = 0
   sum_2 = upSum + downSum
   if (sum_2 > 0.0_dp) then
      outReal(outIdx) = (100.0_dp * (upSum - downSum)) / sum_2
      outIdx = outIdx + 1
   else
      outReal(outIdx) = 0.0_dp
      outIdx = outIdx + 1
   end if
   tempReal = inReal(trailingIdx)
   diff = tempReal - trailingValue
   trailingValue = tempReal
   trailingIdx = trailingIdx + 1
   up = (diff + abs(diff)) * 0.5_dp
   upSum = upSum - up
   downSum = downSum - (up - diff)
   today = today + 1
   do while (today <= endIdx)
      tempReal = inReal(today)
      diff = tempReal - prevValue
      prevValue = tempReal
      up = (diff + abs(diff)) * 0.5_dp
      upSum = upSum + up
      downSum = downSum + (up - diff)
      live = merge(0, 1, (abs(diff) <= 0.0_dp))
      nullRun = iand((nullRun + 1), (live - 1))
      if (.not. (.not. (nullRun >= optInTimePeriod))) then
         nullRun = optInTimePeriod
         upSum = 0.0_dp
         downSum = 0.0_dp
         outReal(outIdx) = 0.0_dp
         outIdx = outIdx + 1
      else
         sum_2 = upSum + downSum
         if (sum_2 > 0.0_dp) then
            outReal(outIdx) = (100.0_dp * (upSum - downSum)) / sum_2
            outIdx = outIdx + 1
         else
            outReal(outIdx) = 0.0_dp
            outIdx = outIdx + 1
         end if
      end if
      tempReal = inReal(trailingIdx)
      diff = tempReal - trailingValue
      trailingValue = tempReal
      trailingIdx = trailingIdx + 1
      up = (diff + abs(diff)) * 0.5_dp
      upSum = upSum - up
      downSum = downSum - (up - diff)
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CMOU

end module ta_func_cmou
