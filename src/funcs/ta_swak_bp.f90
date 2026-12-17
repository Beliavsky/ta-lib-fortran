!> Swiss Army Knife - Band-Pass Filter (Cycle Indicators): TA-Lib's TA_SWAK_BP,
!> translated from its C source (src/ta_func/ta_SWAK_BP.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_swak_bp
use ta_common
use ta_defs
implicit none
private
public :: TA_SWAK_BP_Lookback, TA_SWAK_BP

contains

integer function TA_SWAK_BP_Lookback(optInTimePeriod, optInDelta) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInDelta
   integer :: count4
   integer :: count8
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 5) .or. (optInTimePeriod > 2000)) then
      ta_ret = -1
      return
   end if
   if (optInDelta == (-4e+37_dp)) then
      optInDelta = 0.1_dp
   else if (.not. ((optInDelta >= 5e-2_dp) .and. (optInDelta <= 5e-1_dp))) then
      ta_ret = -1
      return
   end if
   count4 = int(c_ceil((real((11 * optInTimePeriod), dp) / (6.0_dp * optInDelta))))
   count8 = int(c_ceil((real((20 * optInTimePeriod), dp) / (6.0_dp * optInDelta))))
   ta_ret = merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_SWAK_BP), merge(count4, count8,  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_SWAK_BP) == (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_SWAK_BP) <=  &
      100000000))
   return
end function TA_SWAK_BP_Lookback

integer function TA_SWAK_BP(startIdx, endIdx, inReal, optInTimePeriod, optInDelta, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInDelta
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: i
   integer :: outIdx
   integer :: today
   integer :: lookbackTotal
   real(dp) :: w
   real(dp) :: beta
   real(dp) :: t
   real(dp) :: abp
   real(dp) :: c0
   real(dp) :: a1
   real(dp) :: a2
   real(dp) :: x0
   real(dp) :: x1
   real(dp) :: x2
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
      optInTimePeriod = 20
   else if ((optInTimePeriod < 5) .or. (optInTimePeriod > 2000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInDelta == (-4e+37_dp)) then
      optInDelta = 0.1_dp
   else if (.not. ((optInDelta >= 5e-2_dp) .and. (optInDelta <= 5e-1_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_SWAK_BP_Lookback(optInTimePeriod, optInDelta)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   w = (2.0_dp * 3.141592653589793_dp) / real(optInTimePeriod, dp)
   beta = cos(w)
   t = ((4.0_dp * 3.141592653589793_dp) * optInDelta) / real(optInTimePeriod, dp)
   abp = (1.0_dp - sin(t)) / cos(t)
   c0 = (1.0_dp - abp) / 2.0_dp
   a1 = beta * (1.0_dp + abp)
   a2 = -abp
   today = startIdx - lookbackTotal
   x1 = inReal(today)
   x2 = x1
   y1 = 0.0_dp
   y2 = 0.0_dp
   i = lookbackTotal
   do while (i /= 0)
      x0 = inReal(today)
      y = ieee_fma(a1, y1, ieee_fma(a2, y2, (c0 * (x0 - x2))))
      x2 = x1
      x1 = x0
      y2 = y1
      y1 = y
      today = today + 1
      i = i - 1
   end do
   outIdx = 0
   do while (today <= endIdx)
      x0 = inReal(today)
      y = ieee_fma(a1, y1, ieee_fma(a2, y2, (c0 * (x0 - x2))))
      x2 = x1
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
end function TA_SWAK_BP

end module ta_func_swak_bp
