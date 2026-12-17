!> Stochastic Relative Strength Index (Momentum Indicators): TA-Lib's TA_STOCHRSI,
!> translated from its C source (src/ta_func/ta_STOCHRSI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_stochrsi
use ta_common
use ta_defs
use ta_func_rsi
use ta_func_stochf
implicit none
private
public :: TA_STOCHRSI_Lookback, TA_STOCHRSI

contains

integer function TA_STOCHRSI_Lookback(optInTimePeriod, optInFastK_Period, optInFastD_Period, optInFastD_MAType) result(ta_ret)
   integer, value :: optInTimePeriod
   integer, value :: optInFastK_Period
   integer, value :: optInFastD_Period
   integer, value :: optInFastD_MAType
   integer :: retValue
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInFastK_Period == TA_INTEGER_DEFAULT) then
      optInFastK_Period = 5
   else if ((optInFastK_Period < 1) .or. (optInFastK_Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInFastD_Period == TA_INTEGER_DEFAULT) then
      optInFastD_Period = 3
   else if ((optInFastD_Period < 1) .or. (optInFastD_Period > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInFastD_MAType == TA_INTEGER_DEFAULT) .or. (optInFastD_MAType == TA_MAType_DEFAULT)) then
      optInFastD_MAType = 0
   else if ((optInFastD_MAType < 0) .or. (optInFastD_MAType > 16)) then
      ta_ret = -1
      return
   end if
   retValue = TA_RSI_Lookback(optInTimePeriod) + TA_STOCHF_Lookback(optInFastK_Period, optInFastD_Period, optInFastD_MAType)
   ta_ret = retValue
   return
end function TA_STOCHRSI_Lookback

integer function TA_STOCHRSI(startIdx, endIdx, inReal, optInTimePeriod, optInFastK_Period, optInFastD_Period, optInFastD_MAType,  &
   outBegIdx, outNBElement, outFastK, outFastD) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, value :: optInFastK_Period
   integer, value :: optInFastD_Period
   integer, value :: optInFastD_MAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outFastK(0:)
   real(dp), intent(inout) :: outFastD(0:)
   real(dp), allocatable :: tempRSIBuffer(:)
   integer :: retCode
   integer :: lookbackTotal
   integer :: lookbackSTOCHF
   integer :: tempArraySize
   integer :: outBegIdx1
   integer :: outBegIdx2
   integer :: outNbElement1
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
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInFastK_Period == TA_INTEGER_DEFAULT) then
      optInFastK_Period = 5
   else if ((optInFastK_Period < 1) .or. (optInFastK_Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInFastD_Period == TA_INTEGER_DEFAULT) then
      optInFastD_Period = 3
   else if ((optInFastD_Period < 1) .or. (optInFastD_Period > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInFastD_MAType == TA_INTEGER_DEFAULT) .or. (optInFastD_MAType == TA_MAType_DEFAULT)) then
      optInFastD_MAType = 0
   else if ((optInFastD_MAType < 0) .or. (optInFastD_MAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackSTOCHF = TA_STOCHF_Lookback(optInFastK_Period, optInFastD_Period, optInFastD_MAType)
   lookbackTotal = TA_RSI_Lookback(optInTimePeriod) + lookbackSTOCHF
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outBegIdx = startIdx
   tempArraySize = ((endIdx - startIdx) + 1) + lookbackSTOCHF
   if (allocated(tempRSIBuffer)) deallocate (tempRSIBuffer)
   allocate (tempRSIBuffer(0:tempArraySize - 1))
   if (.not. allocated(tempRSIBuffer)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   retCode = TA_RSI((startIdx - lookbackSTOCHF), endIdx, inReal, optInTimePeriod, outBegIdx1, outNbElement1, tempRSIBuffer)
   if ((retCode /= TA_SUCCESS) .or. (outNbElement1 == 0)) then
      if (allocated(tempRSIBuffer)) deallocate (tempRSIBuffer)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_STOCHF(0, (tempArraySize - 1), (tempRSIBuffer), (tempRSIBuffer), tempRSIBuffer, optInFastK_Period,  &
      optInFastD_Period, optInFastD_MAType, outBegIdx2, outNBElement, outFastK, outFastD)
   if (allocated(tempRSIBuffer)) deallocate (tempRSIBuffer)
   if ((retCode /= TA_SUCCESS) .or. (outNBElement == 0)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   ta_ret = TA_SUCCESS
   return
end function TA_STOCHRSI

end module ta_func_stochrsi
