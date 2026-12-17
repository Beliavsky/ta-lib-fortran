!> Ehlers SuperSmoother Filter (Overlap Studies): TA-Lib's TA_SSF,
!> translated from its C source (src/ta_func/ta_SSF.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_ssf
use ta_common
use ta_defs
implicit none
private
public :: TA_SSF_Lookback, TA_SSF

contains

integer function TA_SSF_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   integer :: structural
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if (optInTimePeriod == 1) then
      ta_ret = merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_SSF), merge(0, 0, (TA_Globals%unstablePeriod(TA_FUNC_UNST_SSF) ==  &
         (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_SSF) <= 100000000))
      return
   end if
   structural = optInTimePeriod - 1
   if (structural < 3) then
      structural = 3
   end if
   ta_ret = structural + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_SSF), merge(((((7 * (10 + 2)) * optInTimePeriod) + 30) /  &
      31), ((((7 * (19 + 2)) * optInTimePeriod) + 30) / 31), (TA_Globals%unstablePeriod(TA_FUNC_UNST_SSF) == (100000000 + 4))),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_SSF) <= 100000000))
   return
end function TA_SSF_Lookback

integer function TA_SSF(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: i
   integer :: outIdx
   integer :: today
   integer :: lookbackTotal
   real(dp) :: a1
   real(dp) :: s
   real(dp) :: c1h
   real(dp) :: c2
   real(dp) :: c3
   real(dp) :: x0
   real(dp) :: x1
   real(dp) :: y
   real(dp) :: y1
   real(dp) :: y2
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
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_SSF_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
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
   a1 = exp((((-1.414_dp) * 3.14159_dp) / real(optInTimePeriod, dp)))
   s = sin(((1.414_dp * 3.141592653589793_dp) / (2.0_dp * real(optInTimePeriod, dp))))
   c2 = (2.0_dp * a1) * (1.0_dp - ((2.0_dp * s) * s))
   c3 = -(a1 * a1)
   c1h = 0.5_dp * ((1.0_dp - c2) - c3)
   today = startIdx - lookbackTotal
   y2 = inReal((today + 1))
   y1 = inReal((today + 2))
   x1 = y1
   today = today + 3
   i = lookbackTotal - 3
   do while (i /= 0)
      x0 = inReal(today)
      y = ieee_fma(c2, y1, ieee_fma(c3, y2, (c1h * (x0 + x1))))
      x1 = x0
      y2 = y1
      y1 = y
      today = today + 1
      i = i - 1
   end do
   outIdx = 0
   do while (today <= endIdx)
      x0 = inReal(today)
      y = ieee_fma(c2, y1, ieee_fma(c3, y2, (c1h * (x0 + x1))))
      x1 = x0
      y2 = y1
      y1 = y
      outReal(outIdx) = y
      outIdx = outIdx + 1
      today = today + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_SSF

end module ta_func_ssf
