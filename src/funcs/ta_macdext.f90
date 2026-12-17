!> MACD with controllable MA type (Momentum Indicators): TA-Lib's TA_MACDEXT,
!> translated from its C source (src/ta_func/ta_MACDEXT.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_macdext
use ta_common
use ta_defs
use ta_func_ma
use ta_func_macd
implicit none
private
public :: TA_MACDEXT_Lookback, TA_MACDEXT

contains

integer function TA_MACDEXT_Lookback(optInFastPeriod, optInFastMAType, optInSlowPeriod, optInSlowMAType, optInSignalPeriod,  &
   optInSignalMAType) result(ta_ret)
   integer, value :: optInFastPeriod
   integer, value :: optInFastMAType
   integer, value :: optInSlowPeriod
   integer, value :: optInSlowMAType
   integer, value :: optInSignalPeriod
   integer, value :: optInSignalMAType
   integer :: tempInteger
   integer :: lookbackLargest
   ta_ret = 0
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 12
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInFastMAType == TA_INTEGER_DEFAULT) .or. (optInFastMAType == TA_MAType_DEFAULT)) then
      optInFastMAType = 0
   else if ((optInFastMAType < 0) .or. (optInFastMAType > 16)) then
      ta_ret = -1
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 26
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInSlowMAType == TA_INTEGER_DEFAULT) .or. (optInSlowMAType == TA_MAType_DEFAULT)) then
      optInSlowMAType = 0
   else if ((optInSlowMAType < 0) .or. (optInSlowMAType > 16)) then
      ta_ret = -1
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 1) .or. (optInSignalPeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInSignalMAType == TA_INTEGER_DEFAULT) .or. (optInSignalMAType == TA_MAType_DEFAULT)) then
      optInSignalMAType = 0
   else if ((optInSignalMAType < 0) .or. (optInSignalMAType > 16)) then
      ta_ret = -1
      return
   end if
   lookbackLargest = TA_MA_Lookback(optInFastPeriod, optInFastMAType)
   tempInteger = TA_MA_Lookback(optInSlowPeriod, optInSlowMAType)
   if (tempInteger > lookbackLargest) then
      lookbackLargest = tempInteger
   end if
   ta_ret = lookbackLargest + TA_MA_Lookback(optInSignalPeriod, optInSignalMAType)
   return
end function TA_MACDEXT_Lookback

integer function TA_MACDEXT(startIdx, endIdx, inReal, optInFastPeriod, optInFastMAType, optInSlowPeriod, optInSlowMAType,  &
   optInSignalPeriod, optInSignalMAType, outBegIdx, outNBElement, outMACD, outMACDSignal, outMACDHist) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInFastPeriod
   integer, value :: optInFastMAType
   integer, value :: optInSlowPeriod
   integer, value :: optInSlowMAType
   integer, value :: optInSignalPeriod
   integer, value :: optInSignalMAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outMACD(0:)
   real(dp), intent(inout) :: outMACDSignal(0:)
   real(dp), intent(inout) :: outMACDHist(0:)
   real(dp), allocatable :: slowMABuffer(:)
   real(dp), allocatable :: fastMABuffer(:)
   integer :: retCode
   integer :: tempInteger
   integer :: outBegIdx1
   integer :: outNbElement1
   integer :: outBegIdx2
   integer :: outNbElement2
   integer :: lookbackTotal
   integer :: lookbackSignal
   integer :: lookbackLargest
   integer :: i
   integer :: tempMAType
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 12
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInFastMAType == TA_INTEGER_DEFAULT) .or. (optInFastMAType == TA_MAType_DEFAULT)) then
      optInFastMAType = 0
   else if ((optInFastMAType < 0) .or. (optInFastMAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 26
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInSlowMAType == TA_INTEGER_DEFAULT) .or. (optInSlowMAType == TA_MAType_DEFAULT)) then
      optInSlowMAType = 0
   else if ((optInSlowMAType < 0) .or. (optInSlowMAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 1) .or. (optInSignalPeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInSignalMAType == TA_INTEGER_DEFAULT) .or. (optInSignalMAType == TA_MAType_DEFAULT)) then
      optInSignalMAType = 0
   else if ((optInSignalMAType < 0) .or. (optInSignalMAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((((((optInFastMAType == TA_MAType_EMA) .and. (optInSlowMAType == TA_MAType_EMA)) .and. (optInSignalMAType ==  &
      TA_MAType_EMA)) .and. (optInFastPeriod >= 2)) .and. (optInSlowPeriod >= 2)) .and. (optInSignalPeriod >= 2)) then
      ta_ret = TA_MACD(startIdx, endIdx, inReal, optInFastPeriod, optInSlowPeriod, optInSignalPeriod, outBegIdx, outNBElement,  &
         outMACD, outMACDSignal, outMACDHist)
      return
   end if
   if (optInSlowPeriod < optInFastPeriod) then
      tempInteger = optInSlowPeriod
      optInSlowPeriod = optInFastPeriod
      optInFastPeriod = tempInteger
      tempMAType = optInSlowMAType
      optInSlowMAType = optInFastMAType
      optInFastMAType = tempMAType
   end if
   lookbackLargest = TA_MA_Lookback(optInFastPeriod, optInFastMAType)
   tempInteger = TA_MA_Lookback(optInSlowPeriod, optInSlowMAType)
   if (tempInteger > lookbackLargest) then
      lookbackLargest = tempInteger
   end if
   lookbackSignal = TA_MA_Lookback(optInSignalPeriod, optInSignalMAType)
   lookbackTotal = lookbackSignal + lookbackLargest
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   tempInteger = ((endIdx - startIdx) + 1) + lookbackSignal
   if (allocated(fastMABuffer)) deallocate (fastMABuffer)
   allocate (fastMABuffer(0:tempInteger - 1))
   if (.not. allocated(fastMABuffer)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   if (allocated(slowMABuffer)) deallocate (slowMABuffer)
   allocate (slowMABuffer(0:tempInteger - 1))
   if (.not. allocated(slowMABuffer)) then
      outBegIdx = 0
      outNBElement = 0
      if (allocated(fastMABuffer)) deallocate (fastMABuffer)
      ta_ret = TA_ALLOC_ERR
      return
   end if
   tempInteger = startIdx - lookbackSignal
   retCode = TA_MA(tempInteger, endIdx, inReal, optInSlowPeriod, optInSlowMAType, outBegIdx1, outNbElement1, slowMABuffer)
   if (retCode /= TA_SUCCESS) then
      outBegIdx = 0
      outNBElement = 0
      if (allocated(fastMABuffer)) deallocate (fastMABuffer)
      if (allocated(slowMABuffer)) deallocate (slowMABuffer)
      ta_ret = retCode
      return
   end if
   retCode = TA_MA(tempInteger, endIdx, inReal, optInFastPeriod, optInFastMAType, outBegIdx2, outNbElement2, fastMABuffer)
   if (retCode /= TA_SUCCESS) then
      outBegIdx = 0
      outNBElement = 0
      if (allocated(fastMABuffer)) deallocate (fastMABuffer)
      if (allocated(slowMABuffer)) deallocate (slowMABuffer)
      ta_ret = retCode
      return
   end if
   if ((((outBegIdx1 /= tempInteger) .or. (outBegIdx2 /= tempInteger)) .or. (outNbElement1 /= outNbElement2)) .or. (outNbElement1  &
      /= (((endIdx - startIdx) + 1) + lookbackSignal))) then
      if (allocated(fastMABuffer)) deallocate (fastMABuffer)
      if (allocated(slowMABuffer)) deallocate (slowMABuffer)
      ta_ret = TA_BAD_PARAM
      return
   end if
   do i = 0, outNbElement1 - 1
      fastMABuffer(i) = fastMABuffer(i) - slowMABuffer(i)
   end do
   outMACD(0:0 + ((endIdx - startIdx) + 1) - 1) = fastMABuffer(lookbackSignal:lookbackSignal + ((endIdx - startIdx) + 1) - 1)
   retCode = TA_MA(0, (outNbElement1 - 1), fastMABuffer, optInSignalPeriod, optInSignalMAType, outBegIdx2, outNbElement2,  &
      outMACDSignal)
   if (allocated(fastMABuffer)) deallocate (fastMABuffer)
   if (allocated(slowMABuffer)) deallocate (slowMABuffer)
   if (retCode /= TA_SUCCESS) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   do i = 0, outNbElement2 - 1
      outMACDHist(i) = outMACD(i) - outMACDSignal(i)
   end do
   outBegIdx = startIdx
   outNBElement = outNbElement2
   ta_ret = TA_SUCCESS
   return
end function TA_MACDEXT

end module ta_func_macdext
