!> Wilder's Smoothed Moving Average (Overlap Studies): TA-Lib's TA_RMA,
!> translated from its C source (src/ta_func/ta_RMA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_rma
use ta_common
use ta_defs
implicit none
private
public :: TA_RMA_Lookback, TA_RMA

contains

integer function TA_RMA_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 30
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = (optInTimePeriod - 1) + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_RMA), merge(merge((((10 * ((2 * optInTimePeriod)  &
      - 1)) + 1) / 2), 0, (optInTimePeriod > 1)), merge((((19 * ((2 * optInTimePeriod) - 1)) + 1) / 2), 0, (optInTimePeriod > 1)), &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_RMA) == (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_RMA) <=  &
      100000000))
   return
end function TA_RMA_Lookback

integer function TA_RMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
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
   integer :: nbRMA
   real(dp) :: prevRMA
   real(dp) :: periodTotal
   real(dp) :: wAlpha
   real(dp) :: wBeta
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
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_RMA_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   wBeta = real((optInTimePeriod - 1), dp) / real(optInTimePeriod, dp)
   wAlpha = 1.0_dp - wBeta
   today = startIdx - lookbackTotal
   periodTotal = 0.0_dp
   i = optInTimePeriod
   do
      ta_cond = i > 0
      i = i - 1
      if (.not. ta_cond) exit
      periodTotal = periodTotal + inReal(today)
      today = today + 1
   end do
   prevRMA = periodTotal / optInTimePeriod
   i = lookbackTotal - (optInTimePeriod - 1)
   do while (i /= 0)
      prevRMA = ieee_fma(wBeta, prevRMA, (wAlpha * inReal(today)))
      today = today + 1
      i = i - 1
   end do
   outIdx = 1
   outReal(0) = prevRMA
   nbRMA = (endIdx - startIdx) + 1
   do
      nbRMA = nbRMA - 1
      ta_cond = nbRMA /= 0
      if (.not. ta_cond) exit
      prevRMA = ieee_fma(wBeta, prevRMA, (wAlpha * inReal(today)))
      outReal(outIdx) = prevRMA
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_RMA

end module ta_func_rma
