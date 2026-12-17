!> Triangular Moving Average (Overlap Studies): TA-Lib's TA_TRIMA,
!> translated from its C source (src/ta_func/ta_TRIMA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_trima
use ta_common
use ta_defs
implicit none
private
public :: TA_TRIMA_Lookback, TA_TRIMA

contains

integer function TA_TRIMA_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 30
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_TRIMA_Lookback

integer function TA_TRIMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: lookbackTotal
   real(dp) :: numerator
   real(dp) :: numeratorSub
   real(dp) :: numeratorAdd
   integer :: i
   integer :: outIdx
   integer :: todayIdx
   integer :: trailingIdx
   integer :: middleIdx
   real(dp) :: factor
   real(dp) :: tempReal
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
   lookbackTotal = optInTimePeriod - 1
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   if (mod(optInTimePeriod, 2) == 1) then
      i = shifta(optInTimePeriod, 1)
      factor = real((i + 1), dp) * (i + 1)
      factor = 1.0_dp / factor
      trailingIdx = startIdx - lookbackTotal
      middleIdx = trailingIdx + i
      todayIdx = middleIdx + i
      numerator = 0.0_dp
      numeratorSub = 0.0_dp
      do i = middleIdx, trailingIdx, -1
         tempReal = inReal(i)
         numeratorSub = numeratorSub + tempReal
         numerator = numerator + numeratorSub
      end do
      numeratorAdd = 0.0_dp
      middleIdx = middleIdx + 1
      do i = middleIdx, todayIdx
         tempReal = inReal(i)
         numeratorAdd = numeratorAdd + tempReal
         numerator = numerator + numeratorAdd
      end do
      outIdx = 0
      tempReal = inReal(trailingIdx)
      trailingIdx = trailingIdx + 1
      outReal(outIdx) = numerator * factor
      outIdx = outIdx + 1
      todayIdx = todayIdx + 1
      do while (todayIdx <= endIdx)
         numerator = numerator - numeratorSub
         numeratorSub = numeratorSub - tempReal
         tempReal = inReal(middleIdx)
         middleIdx = middleIdx + 1
         numeratorSub = numeratorSub + tempReal
         numerator = numerator + numeratorAdd
         numeratorAdd = numeratorAdd - tempReal
         tempReal = inReal(todayIdx)
         todayIdx = todayIdx + 1
         numeratorAdd = numeratorAdd + tempReal
         numerator = numerator + tempReal
         tempReal = inReal(trailingIdx)
         trailingIdx = trailingIdx + 1
         outReal(outIdx) = numerator * factor
         outIdx = outIdx + 1
      end do
   else
      i = shifta(optInTimePeriod, 1)
      factor = real(i, dp) * (i + 1)
      factor = 1.0_dp / factor
      trailingIdx = startIdx - lookbackTotal
      middleIdx = (trailingIdx + i) - 1
      todayIdx = middleIdx + i
      numerator = 0.0_dp
      numeratorSub = 0.0_dp
      do i = middleIdx, trailingIdx, -1
         tempReal = inReal(i)
         numeratorSub = numeratorSub + tempReal
         numerator = numerator + numeratorSub
      end do
      numeratorAdd = 0.0_dp
      middleIdx = middleIdx + 1
      do i = middleIdx, todayIdx
         tempReal = inReal(i)
         numeratorAdd = numeratorAdd + tempReal
         numerator = numerator + numeratorAdd
      end do
      outIdx = 0
      tempReal = inReal(trailingIdx)
      trailingIdx = trailingIdx + 1
      outReal(outIdx) = numerator * factor
      outIdx = outIdx + 1
      todayIdx = todayIdx + 1
      do while (todayIdx <= endIdx)
         numerator = numerator - numeratorSub
         numeratorSub = numeratorSub - tempReal
         tempReal = inReal(middleIdx)
         middleIdx = middleIdx + 1
         numeratorSub = numeratorSub + tempReal
         numeratorAdd = numeratorAdd - tempReal
         numerator = numerator + numeratorAdd
         tempReal = inReal(todayIdx)
         todayIdx = todayIdx + 1
         numeratorAdd = numeratorAdd + tempReal
         numerator = numerator + tempReal
         tempReal = inReal(trailingIdx)
         trailingIdx = trailingIdx + 1
         outReal(outIdx) = numerator * factor
         outIdx = outIdx + 1
      end do
   end if
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_TRIMA

end module ta_func_trima
