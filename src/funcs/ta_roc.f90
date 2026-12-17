!> Rate of change : ((price/prevPrice)-1)*100 (Momentum Indicators): TA-Lib's TA_ROC,
!> translated from its C source (src/ta_func/ta_ROC.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_roc
use ta_common
use ta_defs
implicit none
private
public :: TA_ROC_Lookback, TA_ROC

contains

integer function TA_ROC_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_ROC_Lookback

integer function TA_ROC(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: inIdx
   integer :: outIdx
   integer :: trailingIdx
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
      optInTimePeriod = 10
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (startIdx < optInTimePeriod) then
      startIdx = optInTimePeriod
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   inIdx = startIdx
   trailingIdx = startIdx - optInTimePeriod
   do while (inIdx <= endIdx)
      tempReal = inReal(trailingIdx)
      trailingIdx = trailingIdx + 1
      outReal(outIdx) = ((inReal(inIdx) / tempReal) - 1.0_dp) * 100.0_dp
      if (tempReal == 0.0_dp) then
         outReal(outIdx) = 0.0_dp
      end if
      outIdx = outIdx + 1
      inIdx = inIdx + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_ROC

end module ta_func_roc
