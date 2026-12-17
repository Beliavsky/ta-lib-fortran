!> Know Sure Thing with controllable MA type (Momentum Indicators): TA-Lib's TA_KSTEXT,
!> translated from its C source (src/ta_func/ta_KSTEXT.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_kstext
use ta_common
use ta_defs
use ta_func_ma
use ta_func_roc
implicit none
private
public :: TA_KSTEXT_Lookback, TA_KSTEXT

contains

integer function TA_KSTEXT_Lookback(optInROC1Period, optInROC2Period, optInROC3Period, optInROC4Period, optInMA1Period,  &
   optInMA2Period, optInMA3Period, optInMA4Period, optInSignalPeriod, optInROCMAType, optInSignalMAType) result(ta_ret)
   integer, value :: optInROC1Period
   integer, value :: optInROC2Period
   integer, value :: optInROC3Period
   integer, value :: optInROC4Period
   integer, value :: optInMA1Period
   integer, value :: optInMA2Period
   integer, value :: optInMA3Period
   integer, value :: optInMA4Period
   integer, value :: optInSignalPeriod
   integer, value :: optInROCMAType
   integer, value :: optInSignalMAType
   integer :: legMax
   integer :: leg
   ta_ret = 0
   if (optInROC1Period == TA_INTEGER_DEFAULT) then
      optInROC1Period = 10
   else if ((optInROC1Period < 1) .or. (optInROC1Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInROC2Period == TA_INTEGER_DEFAULT) then
      optInROC2Period = 15
   else if ((optInROC2Period < 1) .or. (optInROC2Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInROC3Period == TA_INTEGER_DEFAULT) then
      optInROC3Period = 20
   else if ((optInROC3Period < 1) .or. (optInROC3Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInROC4Period == TA_INTEGER_DEFAULT) then
      optInROC4Period = 30
   else if ((optInROC4Period < 1) .or. (optInROC4Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInMA1Period == TA_INTEGER_DEFAULT) then
      optInMA1Period = 10
   else if ((optInMA1Period < 1) .or. (optInMA1Period > 10000)) then
      ta_ret = -1
      return
   end if
   if (optInMA2Period == TA_INTEGER_DEFAULT) then
      optInMA2Period = 10
   else if ((optInMA2Period < 1) .or. (optInMA2Period > 10000)) then
      ta_ret = -1
      return
   end if
   if (optInMA3Period == TA_INTEGER_DEFAULT) then
      optInMA3Period = 10
   else if ((optInMA3Period < 1) .or. (optInMA3Period > 10000)) then
      ta_ret = -1
      return
   end if
   if (optInMA4Period == TA_INTEGER_DEFAULT) then
      optInMA4Period = 15
   else if ((optInMA4Period < 1) .or. (optInMA4Period > 10000)) then
      ta_ret = -1
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 1) .or. (optInSignalPeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInROCMAType == TA_INTEGER_DEFAULT) .or. (optInROCMAType == TA_MAType_DEFAULT)) then
      optInROCMAType = 0
   else if ((optInROCMAType < 0) .or. (optInROCMAType > 16)) then
      ta_ret = -1
      return
   end if
   if ((optInSignalMAType == TA_INTEGER_DEFAULT) .or. (optInSignalMAType == TA_MAType_DEFAULT)) then
      optInSignalMAType = 0
   else if ((optInSignalMAType < 0) .or. (optInSignalMAType > 16)) then
      ta_ret = -1
      return
   end if
   legMax = optInROC1Period + TA_MA_Lookback(optInMA1Period, optInROCMAType)
   leg = optInROC2Period + TA_MA_Lookback(optInMA2Period, optInROCMAType)
   if (leg > legMax) then
      legMax = leg
   end if
   leg = optInROC3Period + TA_MA_Lookback(optInMA3Period, optInROCMAType)
   if (leg > legMax) then
      legMax = leg
   end if
   leg = optInROC4Period + TA_MA_Lookback(optInMA4Period, optInROCMAType)
   if (leg > legMax) then
      legMax = leg
   end if
   ta_ret = legMax + TA_MA_Lookback(optInSignalPeriod, optInSignalMAType)
   return
end function TA_KSTEXT_Lookback

integer function TA_KSTEXT(startIdx, endIdx, inReal, optInROC1Period, optInROC2Period, optInROC3Period, optInROC4Period,  &
   optInMA1Period, optInMA2Period, optInMA3Period, optInMA4Period, optInSignalPeriod, optInROCMAType, optInSignalMAType,  &
   outBegIdx, outNBElement, outKST, outKSTSignal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInROC1Period
   integer, value :: optInROC2Period
   integer, value :: optInROC3Period
   integer, value :: optInROC4Period
   integer, value :: optInMA1Period
   integer, value :: optInMA2Period
   integer, value :: optInMA3Period
   integer, value :: optInMA4Period
   integer, value :: optInSignalPeriod
   integer, value :: optInROCMAType
   integer, value :: optInSignalMAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outKST(0:)
   real(dp), intent(inout) :: outKSTSignal(0:)
   real(dp), allocatable :: kstBuffer(:)
   real(dp), allocatable :: tempBuffer(:)
   integer :: retCode
   integer :: lookbackTotal
   integer :: lookbackSignal
   integer :: lookbackMA
   integer :: sigStart
   integer :: rocStart1
   integer :: rocStart2
   integer :: rocStart3
   integer :: rocStart4
   integer :: lookbackMA1
   integer :: lookbackMA2
   integer :: lookbackMA3
   integer :: lookbackMA4
   integer :: tempInteger
   integer :: tempBegIdx
   integer :: rocNb
   integer :: kstNb
   integer :: legNb
   integer :: sigNb
   integer :: i
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInROC1Period == TA_INTEGER_DEFAULT) then
      optInROC1Period = 10
   else if ((optInROC1Period < 1) .or. (optInROC1Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInROC2Period == TA_INTEGER_DEFAULT) then
      optInROC2Period = 15
   else if ((optInROC2Period < 1) .or. (optInROC2Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInROC3Period == TA_INTEGER_DEFAULT) then
      optInROC3Period = 20
   else if ((optInROC3Period < 1) .or. (optInROC3Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInROC4Period == TA_INTEGER_DEFAULT) then
      optInROC4Period = 30
   else if ((optInROC4Period < 1) .or. (optInROC4Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInMA1Period == TA_INTEGER_DEFAULT) then
      optInMA1Period = 10
   else if ((optInMA1Period < 1) .or. (optInMA1Period > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInMA2Period == TA_INTEGER_DEFAULT) then
      optInMA2Period = 10
   else if ((optInMA2Period < 1) .or. (optInMA2Period > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInMA3Period == TA_INTEGER_DEFAULT) then
      optInMA3Period = 10
   else if ((optInMA3Period < 1) .or. (optInMA3Period > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInMA4Period == TA_INTEGER_DEFAULT) then
      optInMA4Period = 15
   else if ((optInMA4Period < 1) .or. (optInMA4Period > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 1) .or. (optInSignalPeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInROCMAType == TA_INTEGER_DEFAULT) .or. (optInROCMAType == TA_MAType_DEFAULT)) then
      optInROCMAType = 0
   else if ((optInROCMAType < 0) .or. (optInROCMAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInSignalMAType == TA_INTEGER_DEFAULT) .or. (optInSignalMAType == TA_MAType_DEFAULT)) then
      optInSignalMAType = 0
   else if ((optInSignalMAType < 0) .or. (optInSignalMAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackSignal = TA_MA_Lookback(optInSignalPeriod, optInSignalMAType)
   lookbackMA1 = TA_MA_Lookback(optInMA1Period, optInROCMAType)
   lookbackMA2 = TA_MA_Lookback(optInMA2Period, optInROCMAType)
   lookbackMA3 = TA_MA_Lookback(optInMA3Period, optInROCMAType)
   lookbackMA4 = TA_MA_Lookback(optInMA4Period, optInROCMAType)
   lookbackTotal = optInROC1Period + lookbackMA1
   tempInteger = optInROC2Period + lookbackMA2
   if (tempInteger > lookbackTotal) then
      lookbackTotal = tempInteger
   end if
   tempInteger = optInROC3Period + lookbackMA3
   if (tempInteger > lookbackTotal) then
      lookbackTotal = tempInteger
   end if
   tempInteger = optInROC4Period + lookbackMA4
   if (tempInteger > lookbackTotal) then
      lookbackTotal = tempInteger
   end if
   lookbackTotal = lookbackTotal + lookbackSignal
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   sigStart = startIdx - lookbackSignal
   lookbackMA = lookbackMA1
   if (lookbackMA2 > lookbackMA) then
      lookbackMA = lookbackMA2
   end if
   if (lookbackMA3 > lookbackMA) then
      lookbackMA = lookbackMA3
   end if
   if (lookbackMA4 > lookbackMA) then
      lookbackMA = lookbackMA4
   end if
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      rocStart1 = optInROC1Period
      rocStart2 = optInROC2Period
      rocStart3 = optInROC3Period
      rocStart4 = optInROC4Period
      tempInteger = endIdx + 1
   else
      rocStart1 = sigStart - lookbackMA1
      rocStart2 = sigStart - lookbackMA2
      rocStart3 = sigStart - lookbackMA3
      rocStart4 = sigStart - lookbackMA4
      tempInteger = ((endIdx - sigStart) + 1) + lookbackMA
   end if
   if (allocated(kstBuffer)) deallocate (kstBuffer)
   allocate (kstBuffer(0:tempInteger - 1))
   if (.not. allocated(kstBuffer)) then
      ta_ret = TA_ALLOC_ERR
      return
   end if
   if (allocated(tempBuffer)) deallocate (tempBuffer)
   allocate (tempBuffer(0:tempInteger - 1))
   if (.not. allocated(tempBuffer)) then
      if (allocated(kstBuffer)) deallocate (kstBuffer)
      ta_ret = TA_ALLOC_ERR
      return
   end if
   retCode = TA_ROC(rocStart1, endIdx, inReal, optInROC1Period, tempBegIdx, rocNb, kstBuffer)
   if (retCode /= TA_SUCCESS) then
      if (allocated(kstBuffer)) deallocate (kstBuffer)
      if (allocated(tempBuffer)) deallocate (tempBuffer)
      ta_ret = retCode
      return
   end if
   retCode = TA_MA((sigStart - rocStart1), (rocNb - 1), (kstBuffer), optInMA1Period, optInROCMAType, tempBegIdx, kstNb, kstBuffer)
   if (retCode /= TA_SUCCESS) then
      if (allocated(kstBuffer)) deallocate (kstBuffer)
      if (allocated(tempBuffer)) deallocate (tempBuffer)
      ta_ret = retCode
      return
   end if
   retCode = TA_ROC(rocStart2, endIdx, inReal, optInROC2Period, tempBegIdx, rocNb, tempBuffer)
   if (retCode /= TA_SUCCESS) then
      if (allocated(kstBuffer)) deallocate (kstBuffer)
      if (allocated(tempBuffer)) deallocate (tempBuffer)
      ta_ret = retCode
      return
   end if
   retCode = TA_MA((sigStart - rocStart2), (rocNb - 1), (tempBuffer), optInMA2Period, optInROCMAType, tempBegIdx, legNb,  &
      tempBuffer)
   if (retCode /= TA_SUCCESS) then
      if (allocated(kstBuffer)) deallocate (kstBuffer)
      if (allocated(tempBuffer)) deallocate (tempBuffer)
      ta_ret = retCode
      return
   end if
   do i = 0, kstNb - 1
      kstBuffer(i) = ieee_fma(2.0_dp, tempBuffer(i), kstBuffer(i))
   end do
   retCode = TA_ROC(rocStart3, endIdx, inReal, optInROC3Period, tempBegIdx, rocNb, tempBuffer)
   if (retCode /= TA_SUCCESS) then
      if (allocated(kstBuffer)) deallocate (kstBuffer)
      if (allocated(tempBuffer)) deallocate (tempBuffer)
      ta_ret = retCode
      return
   end if
   retCode = TA_MA((sigStart - rocStart3), (rocNb - 1), (tempBuffer), optInMA3Period, optInROCMAType, tempBegIdx, legNb,  &
      tempBuffer)
   if (retCode /= TA_SUCCESS) then
      if (allocated(kstBuffer)) deallocate (kstBuffer)
      if (allocated(tempBuffer)) deallocate (tempBuffer)
      ta_ret = retCode
      return
   end if
   do i = 0, kstNb - 1
      kstBuffer(i) = ieee_fma(3.0_dp, tempBuffer(i), kstBuffer(i))
   end do
   retCode = TA_ROC(rocStart4, endIdx, inReal, optInROC4Period, tempBegIdx, rocNb, tempBuffer)
   if (retCode /= TA_SUCCESS) then
      if (allocated(kstBuffer)) deallocate (kstBuffer)
      if (allocated(tempBuffer)) deallocate (tempBuffer)
      ta_ret = retCode
      return
   end if
   retCode = TA_MA((sigStart - rocStart4), (rocNb - 1), (tempBuffer), optInMA4Period, optInROCMAType, tempBegIdx, legNb,  &
      tempBuffer)
   if (retCode /= TA_SUCCESS) then
      if (allocated(kstBuffer)) deallocate (kstBuffer)
      if (allocated(tempBuffer)) deallocate (tempBuffer)
      ta_ret = retCode
      return
   end if
   do i = 0, kstNb - 1
      kstBuffer(i) = ieee_fma(4.0_dp, tempBuffer(i), kstBuffer(i))
   end do
   outKST(0:0 + ((endIdx - startIdx) + 1) - 1) = kstBuffer(lookbackSignal:lookbackSignal + ((endIdx - startIdx) + 1) - 1)
   retCode = TA_MA(0, (kstNb - 1), kstBuffer, optInSignalPeriod, optInSignalMAType, tempBegIdx, sigNb, outKSTSignal)
   if (allocated(kstBuffer)) deallocate (kstBuffer)
   if (allocated(tempBuffer)) deallocate (tempBuffer)
   if (retCode /= TA_SUCCESS) then
      ta_ret = retCode
      return
   end if
   outBegIdx = startIdx
   outNBElement = sigNb
   ta_ret = TA_SUCCESS
   return
end function TA_KSTEXT

end module ta_func_kstext
