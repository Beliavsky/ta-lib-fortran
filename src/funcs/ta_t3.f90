!> Triple Exponential Moving Average (T3) (Overlap Studies): TA-Lib's TA_T3,
!> translated from its C source (src/ta_func/ta_T3.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_t3
use ta_common
use ta_defs
implicit none
private
public :: TA_T3_Lookback, TA_T3

contains

integer function TA_T3_Lookback(optInTimePeriod, optInVFactor) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInVFactor
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 5
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInVFactor == (-4e+37_dp)) then
      optInVFactor = 0.7_dp
   else if (.not. ((optInVFactor >= 0e0_dp) .and. (optInVFactor <= 1e0_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = (6 * (optInTimePeriod - 1)) + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_T3), merge(merge(((((11 * (4 + 4)) *  &
      optInTimePeriod) + 7) / 8), 0, (optInTimePeriod > 1)), merge(((((11 * (8 + 4)) * optInTimePeriod) + 7) / 8), 0,  &
      (optInTimePeriod > 1)), (TA_Globals%unstablePeriod(TA_FUNC_UNST_T3) == (100000000 + 4))),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_T3) <= 100000000))
   return
end function TA_T3_Lookback

integer function TA_T3(startIdx, endIdx, inReal, optInTimePeriod, optInVFactor, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInVFactor
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: outIdx
   integer :: lookbackTotal
   integer :: today
   integer :: i
   real(dp) :: k
   real(dp) :: one_minus_k
   real(dp) :: e1
   real(dp) :: e2
   real(dp) :: e3
   real(dp) :: e4
   real(dp) :: e5
   real(dp) :: e6
   real(dp) :: c1
   real(dp) :: c2
   real(dp) :: c3
   real(dp) :: c4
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
      optInTimePeriod = 5
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInVFactor == (-4e+37_dp)) then
      optInVFactor = 0.7_dp
   else if (.not. ((optInVFactor >= 0e0_dp) .and. (optInVFactor <= 1e0_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_T3_Lookback(optInTimePeriod, optInVFactor)
   if (startIdx <= lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outNBElement = 0
      outBegIdx = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInTimePeriod == 1) then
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
   outBegIdx = startIdx
   today = startIdx - lookbackTotal
   k = 2.0_dp / (optInTimePeriod + 1.0_dp)
   one_minus_k = 1.0_dp - k
   tempReal = inReal(today)
   today = today + 1
   do i = (optInTimePeriod - 1), 0 + 1, -1
      tempReal = tempReal + inReal(today)
      today = today + 1
   end do
   e1 = tempReal / optInTimePeriod
   tempReal = e1
   do i = (optInTimePeriod - 1), 0 + 1, -1
      e1 = ieee_fma(one_minus_k, e1, (k * inReal(today)))
      today = today + 1
      tempReal = tempReal + e1
   end do
   e2 = tempReal / optInTimePeriod
   tempReal = e2
   do i = (optInTimePeriod - 1), 0 + 1, -1
      e1 = ieee_fma(one_minus_k, e1, (k * inReal(today)))
      today = today + 1
      e2 = ieee_fma(one_minus_k, e2, (k * e1))
      tempReal = tempReal + e2
   end do
   e3 = tempReal / optInTimePeriod
   tempReal = e3
   do i = (optInTimePeriod - 1), 0 + 1, -1
      e1 = ieee_fma(one_minus_k, e1, (k * inReal(today)))
      today = today + 1
      e2 = ieee_fma(one_minus_k, e2, (k * e1))
      e3 = ieee_fma(one_minus_k, e3, (k * e2))
      tempReal = tempReal + e3
   end do
   e4 = tempReal / optInTimePeriod
   tempReal = e4
   do i = (optInTimePeriod - 1), 0 + 1, -1
      e1 = ieee_fma(one_minus_k, e1, (k * inReal(today)))
      today = today + 1
      e2 = ieee_fma(one_minus_k, e2, (k * e1))
      e3 = ieee_fma(one_minus_k, e3, (k * e2))
      e4 = ieee_fma(one_minus_k, e4, (k * e3))
      tempReal = tempReal + e4
   end do
   e5 = tempReal / optInTimePeriod
   tempReal = e5
   do i = (optInTimePeriod - 1), 0 + 1, -1
      e1 = ieee_fma(one_minus_k, e1, (k * inReal(today)))
      today = today + 1
      e2 = ieee_fma(one_minus_k, e2, (k * e1))
      e3 = ieee_fma(one_minus_k, e3, (k * e2))
      e4 = ieee_fma(one_minus_k, e4, (k * e3))
      e5 = ieee_fma(one_minus_k, e5, (k * e4))
      tempReal = tempReal + e5
   end do
   e6 = tempReal / optInTimePeriod
   do while (today <= startIdx)
      e1 = ieee_fma(one_minus_k, e1, (k * inReal(today)))
      today = today + 1
      e2 = ieee_fma(one_minus_k, e2, (k * e1))
      e3 = ieee_fma(one_minus_k, e3, (k * e2))
      e4 = ieee_fma(one_minus_k, e4, (k * e3))
      e5 = ieee_fma(one_minus_k, e5, (k * e4))
      e6 = ieee_fma(one_minus_k, e6, (k * e5))
   end do
   tempReal = optInVFactor * optInVFactor
   c1 = -(tempReal * optInVFactor)
   c2 = 3.0_dp * (tempReal - c1)
   c3 = ((-6.0_dp) * tempReal) - (3.0_dp * (optInVFactor - c1))
   c4 = ieee_fma(3.0_dp, tempReal, (ieee_fma(3.0_dp, optInVFactor, 1.0_dp) - c1))
   outIdx = 0
   outReal(outIdx) = ieee_fma(c4, e3, ieee_fma(c3, e4, ieee_fma(c1, e6, (c2 * e5))))
   outIdx = outIdx + 1
   do while (today <= endIdx)
      e1 = ieee_fma(one_minus_k, e1, (k * inReal(today)))
      today = today + 1
      e2 = ieee_fma(one_minus_k, e2, (k * e1))
      e3 = ieee_fma(one_minus_k, e3, (k * e2))
      e4 = ieee_fma(one_minus_k, e4, (k * e3))
      e5 = ieee_fma(one_minus_k, e5, (k * e4))
      e6 = ieee_fma(one_minus_k, e6, (k * e5))
      outReal(outIdx) = ieee_fma(c4, e3, ieee_fma(c3, e4, ieee_fma(c1, e6, (c2 * e5))))
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_T3

end module ta_func_t3
