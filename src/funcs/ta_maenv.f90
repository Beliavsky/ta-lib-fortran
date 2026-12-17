!> Moving Average Envelope (Overlap Studies): TA-Lib's TA_MAENV,
!> translated from its C source (src/ta_func/ta_MAENV.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_maenv
use ta_common
use ta_defs
use ta_func_ma
implicit none
private
public :: TA_MAENV_Lookback, TA_MAENV

contains

integer function TA_MAENV_Lookback(optInTimePeriod, optInPercentUp, optInPercentDn, optInMAType) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInPercentUp
   real(dp), value :: optInPercentDn
   integer, value :: optInMAType
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if (optInPercentUp == (-4e+37_dp)) then
      optInPercentUp = 10
   else if (.not. ((optInPercentUp >= (-3e+37_dp)) .and. (optInPercentUp <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInPercentDn == (-4e+37_dp)) then
      optInPercentDn = 10
   else if (.not. ((optInPercentDn >= (-3e+37_dp)) .and. (optInPercentDn <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if ((optInMAType == TA_INTEGER_DEFAULT) .or. (optInMAType == TA_MAType_DEFAULT)) then
      optInMAType = 0
   else if ((optInMAType < 0) .or. (optInMAType > 16)) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_MA_Lookback(optInTimePeriod, optInMAType)
   return
end function TA_MAENV_Lookback

integer function TA_MAENV(startIdx, endIdx, inReal, optInTimePeriod, optInPercentUp, optInPercentDn, optInMAType, outBegIdx,  &
   outNBElement, outRealUpperBand, outRealMiddleBand, outRealLowerBand) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInPercentUp
   real(dp), value :: optInPercentDn
   integer, value :: optInMAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outRealUpperBand(0:)
   real(dp), intent(inout) :: outRealMiddleBand(0:)
   real(dp), intent(inout) :: outRealLowerBand(0:)
   integer :: retCode
   integer :: i
   real(dp) :: upFactor
   real(dp) :: dnFactor
   real(dp) :: middle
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
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInPercentUp == (-4e+37_dp)) then
      optInPercentUp = 10
   else if (.not. ((optInPercentUp >= (-3e+37_dp)) .and. (optInPercentUp <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInPercentDn == (-4e+37_dp)) then
      optInPercentDn = 10
   else if (.not. ((optInPercentDn >= (-3e+37_dp)) .and. (optInPercentDn <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInMAType == TA_INTEGER_DEFAULT) .or. (optInMAType == TA_MAType_DEFAULT)) then
      optInMAType = 0
   else if ((optInMAType < 0) .or. (optInMAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (TA_MA_Lookback(optInTimePeriod, optInMAType) > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   retCode = TA_MA(startIdx, endIdx, inReal, optInTimePeriod, optInMAType, outBegIdx, outNBElement, outRealMiddleBand)
   if (retCode /= TA_SUCCESS) then
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   upFactor = 1.0_dp + (optInPercentUp / 100.0_dp)
   dnFactor = 1.0_dp - (optInPercentDn / 100.0_dp)
   do i = 0, outNBElement - 1
      middle = outRealMiddleBand(i)
      outRealUpperBand(i) = middle * upFactor
      outRealLowerBand(i) = middle * dnFactor
   end do
   ta_ret = TA_SUCCESS
   return
end function TA_MAENV

end module ta_func_maenv
