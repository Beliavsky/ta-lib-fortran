!> Kaufman Efficiency Ratio (Momentum Indicators): TA-Lib's TA_ER,
!> translated from its C source (src/ta_func/ta_ER.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_er
use ta_common
use ta_defs
implicit none
private
public :: TA_ER_Lookback, TA_ER

contains

integer function TA_ER_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_ER_Lookback

integer function TA_ER(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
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
   real(dp) :: sumROC1
   real(dp) :: periodROC
   real(dp) :: tempReal
   real(dp) :: tempReal2
   real(dp) :: trailingValue
   logical :: ta_cond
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
      optInTimePeriod = 10
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_ER_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   sumROC1 = 0.0_dp
   nullRun = 0
   today = startIdx - lookbackTotal
   trailingIdx = today
   i = optInTimePeriod
   do
      ta_cond = i > 0
      i = i - 1
      if (.not. ta_cond) exit
      tempReal = inReal(today)
      today = today + 1
      tempReal = tempReal - inReal(today)
      sumROC1 = sumROC1 + abs(tempReal)
      live = merge(0, 1, (abs(tempReal) <= 0.0_dp))
      nullRun = iand((nullRun + 1), (live - 1))
   end do
   tempReal = inReal(today)
   tempReal2 = inReal(trailingIdx)
   trailingIdx = trailingIdx + 1
   periodROC = tempReal - tempReal2
   trailingValue = tempReal2
   if ((sumROC1 <= 0.0_dp) .or. (sumROC1 <= periodROC)) then
      outReal(0) = 1.0_dp
   else
      tempReal = abs((periodROC / sumROC1))
      if (tempReal > 1.0_dp) then
         tempReal = 1.0_dp
      end if
      outReal(0) = tempReal
   end if
   outIdx = 1
   today = today + 1
   do while (today <= endIdx)
      tempReal = inReal(today)
      tempReal2 = inReal(trailingIdx)
      trailingIdx = trailingIdx + 1
      periodROC = tempReal - tempReal2
      sumROC1 = sumROC1 - abs((trailingValue - tempReal2))
      sumROC1 = sumROC1 + abs((tempReal - inReal((today - 1))))
      live = merge(0, 1, (abs((tempReal - inReal((today - 1)))) <= 0.0_dp))
      nullRun = iand((nullRun + 1), (live - 1))
      if (.not. (.not. (nullRun >= optInTimePeriod))) then
         nullRun = optInTimePeriod
         sumROC1 = 0.0_dp
         outReal(outIdx) = 1.0_dp
         outIdx = outIdx + 1
      else if ((sumROC1 <= 0.0_dp) .or. (sumROC1 <= periodROC)) then
         outReal(outIdx) = 1.0_dp
         outIdx = outIdx + 1
      else
         tempReal = abs((periodROC / sumROC1))
         if (tempReal > 1.0_dp) then
            tempReal = 1.0_dp
         end if
         outReal(outIdx) = tempReal
         outIdx = outIdx + 1
      end if
      trailingValue = tempReal2
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_ER

end module ta_func_er
