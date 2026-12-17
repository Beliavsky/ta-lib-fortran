!> Detrended Price Oscillator (Momentum Indicators): TA-Lib's TA_DPO,
!> translated from its C source (src/ta_func/ta_DPO.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_dpo
use ta_common
use ta_defs
implicit none
private
public :: TA_DPO_Lookback, TA_DPO

contains

integer function TA_DPO_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = merge((optInTimePeriod - 1), ((optInTimePeriod / 2) + 1), ((optInTimePeriod - 1) > ((optInTimePeriod / 2) + 1)))
   return
end function TA_DPO_Lookback

integer function TA_DPO(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: periodTotal
   real(dp) :: tempReal
   real(dp) :: dispVal
   integer :: i
   integer :: outIdx
   integer :: trailingIdx
   integer :: dispIdx
   integer :: lookbackTotal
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
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_DPO_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   periodTotal = 0.0_dp
   trailingIdx = startIdx - (optInTimePeriod - 1)
   dispIdx = startIdx - ((optInTimePeriod / 2) + 1)
   i = trailingIdx
   do while (i < startIdx)
      periodTotal = periodTotal + inReal(i)
      i = i + 1
   end do
   outIdx = 0
   do while (i <= endIdx)
      periodTotal = periodTotal + inReal(i)
      i = i + 1
      tempReal = periodTotal
      periodTotal = periodTotal - inReal(trailingIdx)
      trailingIdx = trailingIdx + 1
      dispVal = inReal(dispIdx)
      dispIdx = dispIdx + 1
      outReal(outIdx) = dispVal - (tempReal / real(optInTimePeriod, dp))
      outIdx = outIdx + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_DPO

end module ta_func_dpo
