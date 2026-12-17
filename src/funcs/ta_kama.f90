!> Kaufman Adaptive Moving Average (Overlap Studies): TA-Lib's TA_KAMA,
!> translated from its C source (src/ta_func/ta_KAMA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_kama
use ta_common
use ta_defs
implicit none
private
public :: TA_KAMA_Lookback, TA_KAMA

contains

integer function TA_KAMA_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   integer :: root
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 30
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   root = int(sqrt(real(optInTimePeriod, dp)))
   if (optInTimePeriod == 1) then
      ta_ret = merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_KAMA), merge(0, 0, (TA_Globals%unstablePeriod(TA_FUNC_UNST_KAMA) ==  &
         (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_KAMA) <= 100000000))
      return
   end if
   ta_ret = optInTimePeriod + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_KAMA), merge(((25 * 4) * root), ((25 * 8) * root),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_KAMA) == (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_KAMA) <=  &
      100000000))
   return
end function TA_KAMA_Lookback

integer function TA_KAMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: constMax
   real(dp) :: constDiff
   real(dp) :: tempReal
   real(dp) :: tempReal2
   real(dp) :: sumROC1
   real(dp) :: periodROC
   real(dp) :: prevKAMA
   integer :: i
   integer :: today
   integer :: outIdx
   integer :: lookbackTotal
   integer :: trailingIdx
   integer :: nullRun
   integer :: live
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
      optInTimePeriod = 30
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   constMax = 2.0_dp / (30.0_dp + 1.0_dp)
   constDiff = (2.0_dp / (2.0_dp + 1.0_dp)) - constMax
   outBegIdx = 0
   outNBElement = 0
   if (optInTimePeriod == 1) then
      lookbackTotal = TA_KAMA_Lookback(optInTimePeriod)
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
   lookbackTotal = TA_KAMA_Lookback(optInTimePeriod)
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
   prevKAMA = inReal((today - 1))
   tempReal = inReal(today)
   tempReal2 = inReal(trailingIdx)
   trailingIdx = trailingIdx + 1
   periodROC = tempReal - tempReal2
   trailingValue = tempReal2
   if ((sumROC1 <= 0.0_dp) .or. (sumROC1 <= periodROC)) then
      tempReal = 1.0_dp
   else
      tempReal = abs((periodROC / sumROC1))
      if (tempReal > 1.0_dp) then
         tempReal = 1.0_dp
      end if
   end if
   tempReal = ieee_fma(tempReal, constDiff, constMax)
   tempReal = tempReal * tempReal
   prevKAMA = ieee_fma((inReal(today) - prevKAMA), tempReal, prevKAMA)
   today = today + 1
   do while (today <= startIdx)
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
         tempReal = 1.0_dp
      else if ((sumROC1 <= 0.0_dp) .or. (sumROC1 <= periodROC)) then
         tempReal = 1.0_dp
      else
         tempReal = abs((periodROC / sumROC1))
         if (tempReal > 1.0_dp) then
            tempReal = 1.0_dp
         end if
      end if
      trailingValue = tempReal2
      tempReal = ieee_fma(tempReal, constDiff, constMax)
      tempReal = tempReal * tempReal
      prevKAMA = ieee_fma((inReal(today) - prevKAMA), tempReal, prevKAMA)
      today = today + 1
   end do
   outReal(0) = prevKAMA
   outIdx = 1
   outBegIdx = today - 1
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
         tempReal = 1.0_dp
      else if ((sumROC1 <= 0.0_dp) .or. (sumROC1 <= periodROC)) then
         tempReal = 1.0_dp
      else
         tempReal = abs((periodROC / sumROC1))
         if (tempReal > 1.0_dp) then
            tempReal = 1.0_dp
         end if
      end if
      trailingValue = tempReal2
      tempReal = ieee_fma(tempReal, constDiff, constMax)
      tempReal = tempReal * tempReal
      prevKAMA = ieee_fma((inReal(today) - prevKAMA), tempReal, prevKAMA)
      today = today + 1
      outReal(outIdx) = prevKAMA
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_KAMA

end module ta_func_kama
