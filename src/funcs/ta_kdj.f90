!> KDJ Stochastic (Momentum Indicators): TA-Lib's TA_KDJ,
!> translated from its C source (src/ta_func/ta_KDJ.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_kdj
use ta_common
use ta_defs
use ta_func_stoch
implicit none
private
public :: TA_KDJ_Lookback, TA_KDJ

contains

integer function TA_KDJ_Lookback(optInFastK_Period, optInSlowK_Period, optInSlowK_MAType, optInSlowD_Period, optInSlowD_MAType)  &
   result(ta_ret)
   integer, value :: optInFastK_Period
   integer, value :: optInSlowK_Period
   integer, value :: optInSlowK_MAType
   integer, value :: optInSlowD_Period
   integer, value :: optInSlowD_MAType
   ta_ret = 0
   if (optInFastK_Period == TA_INTEGER_DEFAULT) then
      optInFastK_Period = 9
   else if ((optInFastK_Period < 1) .or. (optInFastK_Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSlowK_Period == TA_INTEGER_DEFAULT) then
      optInSlowK_Period = 3
   else if ((optInSlowK_Period < 1) .or. (optInSlowK_Period > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInSlowK_MAType == TA_INTEGER_DEFAULT) .or. (optInSlowK_MAType == TA_MAType_DEFAULT)) then
      optInSlowK_MAType = 13
   else if ((optInSlowK_MAType < 0) .or. (optInSlowK_MAType > 16)) then
      ta_ret = -1
      return
   end if
   if (optInSlowD_Period == TA_INTEGER_DEFAULT) then
      optInSlowD_Period = 3
   else if ((optInSlowD_Period < 1) .or. (optInSlowD_Period > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInSlowD_MAType == TA_INTEGER_DEFAULT) .or. (optInSlowD_MAType == TA_MAType_DEFAULT)) then
      optInSlowD_MAType = 13
   else if ((optInSlowD_MAType < 0) .or. (optInSlowD_MAType > 16)) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_STOCH_Lookback(optInFastK_Period, optInSlowK_Period, optInSlowK_MAType, optInSlowD_Period, optInSlowD_MAType)
   return
end function TA_KDJ_Lookback

integer function TA_KDJ(startIdx, endIdx, inHigh, inLow, inClose, optInFastK_Period, optInSlowK_Period, optInSlowK_MAType,  &
   optInSlowD_Period, optInSlowD_MAType, outBegIdx, outNBElement, outK, outD, outJ) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInFastK_Period
   integer, value :: optInSlowK_Period
   integer, value :: optInSlowK_MAType
   integer, value :: optInSlowD_Period
   integer, value :: optInSlowD_MAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outK(0:)
   real(dp), intent(inout) :: outD(0:)
   real(dp), intent(inout) :: outJ(0:)
   integer :: retCode
   integer :: i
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
   if (optInFastK_Period == TA_INTEGER_DEFAULT) then
      optInFastK_Period = 9
   else if ((optInFastK_Period < 1) .or. (optInFastK_Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowK_Period == TA_INTEGER_DEFAULT) then
      optInSlowK_Period = 3
   else if ((optInSlowK_Period < 1) .or. (optInSlowK_Period > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInSlowK_MAType == TA_INTEGER_DEFAULT) .or. (optInSlowK_MAType == TA_MAType_DEFAULT)) then
      optInSlowK_MAType = 13
   else if ((optInSlowK_MAType < 0) .or. (optInSlowK_MAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowD_Period == TA_INTEGER_DEFAULT) then
      optInSlowD_Period = 3
   else if ((optInSlowD_Period < 1) .or. (optInSlowD_Period > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInSlowD_MAType == TA_INTEGER_DEFAULT) .or. (optInSlowD_MAType == TA_MAType_DEFAULT)) then
      optInSlowD_MAType = 13
   else if ((optInSlowD_MAType < 0) .or. (optInSlowD_MAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_KDJ_Lookback(optInFastK_Period, optInSlowK_Period, optInSlowK_MAType, optInSlowD_Period, optInSlowD_MAType)
   if (lookbackTotal > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   retCode = TA_STOCH(startIdx, endIdx, inHigh, inLow, inClose, optInFastK_Period, optInSlowK_Period, optInSlowK_MAType,  &
      optInSlowD_Period, optInSlowD_MAType, outBegIdx, outNBElement, outK, outD)
   if ((retCode /= TA_SUCCESS) .or. (outNBElement == 0)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   do i = 0, outNBElement - 1
      outJ(i) = (3.0_dp * outK(i)) - (2.0_dp * outD(i))
   end do
   ta_ret = TA_SUCCESS
   return
end function TA_KDJ

end module ta_func_kdj
