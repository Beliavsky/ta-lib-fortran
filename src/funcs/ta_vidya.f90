!> Variable Index Dynamic Average (Overlap Studies): TA-Lib's TA_VIDYA,
!> translated from its C source (src/ta_func/ta_VIDYA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_vidya
use ta_common
use ta_defs
implicit none
private
public :: TA_VIDYA_Lookback, TA_VIDYA

contains

integer function TA_VIDYA_Lookback(optInTimePeriod, optInCMOPeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   integer, value :: optInCMOPeriod
   integer :: root
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 12
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInCMOPeriod == TA_INTEGER_DEFAULT) then
      optInCMOPeriod = 9
   else if ((optInCMOPeriod < 2) .or. (optInCMOPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   root = int(sqrt(real(optInCMOPeriod, dp)))
   if (optInTimePeriod == 1) then
      ta_ret = merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_VIDYA), merge(0, 0, (TA_Globals%unstablePeriod(TA_FUNC_UNST_VIDYA) ==  &
         (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_VIDYA) <= 100000000))
      return
   end if
   ta_ret = optInCMOPeriod + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_VIDYA), merge(merge(100000000, (((2 * 4) *  &
      (optInTimePeriod + 1)) * root), ((((2 * 4) * (optInTimePeriod + 1)) * root) > 100000000)), merge(100000000, (((2 * 8) *  &
      (optInTimePeriod + 1)) * root), ((((2 * 8) * (optInTimePeriod + 1)) * root) > 100000000)),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_VIDYA) == (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_VIDYA) <=  &
      100000000))
   return
end function TA_VIDYA_Lookback

integer function TA_VIDYA(startIdx, endIdx, inReal, optInTimePeriod, optInCMOPeriod, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, value :: optInCMOPeriod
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
   real(dp) :: alpha
   real(dp) :: k
   real(dp) :: prevVIDYA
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
   if (optInCMOPeriod == TA_INTEGER_DEFAULT) then
      optInCMOPeriod = 9
   else if ((optInCMOPeriod < 2) .or. (optInCMOPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   if (optInTimePeriod == 1) then
      lookbackTotal = TA_VIDYA_Lookback(optInTimePeriod, optInCMOPeriod)
      if (startIdx < lookbackTotal) then
         startIdx = lookbackTotal
      end if
      if (startIdx > endIdx) then
         ta_ret = TA_SUCCESS
         return
      end if
      outBegIdx = startIdx
      outIdx = 0
      today = startIdx
      do while (today <= endIdx)
         outReal(outIdx) = inReal(today)
         outIdx = outIdx + 1
         today = today + 1
      end do
      outNBElement = outIdx
      ta_ret = TA_SUCCESS
      return
   end if
   lookbackTotal = TA_VIDYA_Lookback(optInTimePeriod, optInCMOPeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   alpha = 2.0_dp / real((optInTimePeriod + 1), dp)
   today = startIdx - lookbackTotal
   trailingIdx = today + 1
   prevValue = inReal(today)
   trailingValue = prevValue
   prevVIDYA = prevValue
   upSum = 0.0_dp
   downSum = 0.0_dp
   nullRun = 0
   do i = 0, optInCMOPeriod - 1
      today = today + 1
      tempReal = inReal(today)
      diff = tempReal - prevValue
      prevValue = tempReal
      up = (diff + abs(diff)) * 0.5_dp
      upSum = upSum + up
      downSum = downSum + (up - diff)
      live = merge(0, 1, (abs(diff) <= 0.0_dp))
      nullRun = iand((nullRun + 1), (live - 1))
      sum_2 = upSum + downSum
      if (sum_2 > 0.0_dp) then
         k = alpha * (abs(((100.0_dp * (upSum - downSum)) / sum_2)) / 100.0_dp)
      else
         k = 0.0_dp
      end if
      prevVIDYA = ieee_fma((prevValue - prevVIDYA), k, prevVIDYA)
   end do
   tempReal = inReal(trailingIdx)
   diff = tempReal - trailingValue
   trailingValue = tempReal
   trailingIdx = trailingIdx + 1
   up = (diff + abs(diff)) * 0.5_dp
   upSum = upSum - up
   downSum = downSum - (up - diff)
   today = today + 1
   do while (today <= startIdx)
      tempReal = inReal(today)
      diff = tempReal - prevValue
      prevValue = tempReal
      up = (diff + abs(diff)) * 0.5_dp
      upSum = upSum + up
      downSum = downSum + (up - diff)
      live = merge(0, 1, (abs(diff) <= 0.0_dp))
      nullRun = iand((nullRun + 1), (live - 1))
      if (.not. (.not. (nullRun >= optInCMOPeriod))) then
         nullRun = optInCMOPeriod
         upSum = 0.0_dp
         downSum = 0.0_dp
         k = 0.0_dp
      else
         sum_2 = upSum + downSum
         if (sum_2 > 0.0_dp) then
            k = alpha * (abs(((100.0_dp * (upSum - downSum)) / sum_2)) / 100.0_dp)
         else
            k = 0.0_dp
         end if
      end if
      prevVIDYA = ieee_fma((prevValue - prevVIDYA), k, prevVIDYA)
      tempReal = inReal(trailingIdx)
      diff = tempReal - trailingValue
      trailingValue = tempReal
      trailingIdx = trailingIdx + 1
      up = (diff + abs(diff)) * 0.5_dp
      upSum = upSum - up
      downSum = downSum - (up - diff)
      today = today + 1
   end do
   outReal(0) = prevVIDYA
   outIdx = 1
   do while (today <= endIdx)
      tempReal = inReal(today)
      diff = tempReal - prevValue
      prevValue = tempReal
      up = (diff + abs(diff)) * 0.5_dp
      upSum = upSum + up
      downSum = downSum + (up - diff)
      live = merge(0, 1, (abs(diff) <= 0.0_dp))
      nullRun = iand((nullRun + 1), (live - 1))
      if (.not. (.not. (nullRun >= optInCMOPeriod))) then
         nullRun = optInCMOPeriod
         upSum = 0.0_dp
         downSum = 0.0_dp
         k = 0.0_dp
      else
         sum_2 = upSum + downSum
         if (sum_2 > 0.0_dp) then
            k = alpha * (abs(((100.0_dp * (upSum - downSum)) / sum_2)) / 100.0_dp)
         else
            k = 0.0_dp
         end if
      end if
      prevVIDYA = ieee_fma((prevValue - prevVIDYA), k, prevVIDYA)
      outReal(outIdx) = prevVIDYA
      outIdx = outIdx + 1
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
end function TA_VIDYA

end module ta_func_vidya
