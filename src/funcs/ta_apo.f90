!> Absolute Price Oscillator (Momentum Indicators): TA-Lib's TA_APO,
!> translated from its C source (src/ta_func/ta_APO.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_apo
use ta_common
use ta_defs
use ta_func_ema
use ta_func_ma
implicit none
private
public :: TA_APO_Lookback, TA_APO

contains

integer function TA_APO_Lookback(optInFastPeriod, optInSlowPeriod, optInMAType) result(ta_ret)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInMAType
   ta_ret = 0
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 12
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 26
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInMAType == TA_INTEGER_DEFAULT) .or. (optInMAType == TA_MAType_DEFAULT)) then
      optInMAType = 1
   else if ((optInMAType < 0) .or. (optInMAType > 16)) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_MA_Lookback(merge(optInSlowPeriod, optInFastPeriod, (optInSlowPeriod > optInFastPeriod)), optInMAType)
   return
end function TA_APO_Lookback

integer function TA_APO(startIdx, endIdx, inReal, optInFastPeriod, optInSlowPeriod, optInMAType, outBegIdx, outNBElement,  &
   outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInMAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp), allocatable :: tempBuffer(:)
   integer :: retCode
   integer :: tempInteger
   integer :: fastBeg
   integer :: fastNb
   integer :: offset
   integer :: i
   real(dp) :: u_fastTotal
   real(dp) :: u_slowTotal
   real(dp) :: u_fastValue
   real(dp) :: u_slowValue
   integer :: u_i
   integer :: u_j
   integer :: u_outIdx
   integer :: u_fastStart
   integer :: u_slowStart
   integer :: u_fastTrailing
   integer :: u_slowTrailing
   real(dp) :: u_eFastK
   real(dp) :: u_eSlowK
   real(dp) :: u_eFast
   real(dp) :: u_eSlow
   real(dp) :: u_eX
   real(dp) :: u_eFastBeta
   real(dp) :: u_eSlowBeta
   integer :: u_eN
   integer :: u_eToday
   integer :: u_eFastToday
   integer :: u_eSlowToday
   integer :: u_eSlowStart
   integer :: u_eOutIdx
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
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 26
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInMAType == TA_INTEGER_DEFAULT) .or. (optInMAType == TA_MAType_DEFAULT)) then
      optInMAType = 1
   else if ((optInMAType < 0) .or. (optInMAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (TA_MA_Lookback(merge(optInSlowPeriod, optInFastPeriod, (optInSlowPeriod > optInFastPeriod)), optInMAType) > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInMAType == TA_MAType_SMA) then
      if (optInSlowPeriod < optInFastPeriod) then
         tempInteger = optInSlowPeriod
         optInSlowPeriod = optInFastPeriod
         optInFastPeriod = tempInteger
      end if
      u_fastStart = optInFastPeriod - 1
      if (u_fastStart < startIdx) then
         u_fastStart = startIdx
      end if
      u_slowStart = optInSlowPeriod - 1
      if (u_slowStart < startIdx) then
         u_slowStart = startIdx
      end if
      u_fastTrailing = u_fastStart - (optInFastPeriod - 1)
      u_fastTotal = 0.0_dp
      do u_j = u_fastTrailing, u_fastStart - 1
         u_fastTotal = u_fastTotal + inReal(u_j)
      end do
      u_slowTrailing = u_slowStart - (optInSlowPeriod - 1)
      u_slowTotal = 0.0_dp
      do u_j = u_slowTrailing, u_slowStart - 1
         u_slowTotal = u_slowTotal + inReal(u_j)
      end do
      do u_i = u_fastStart, u_slowStart - 1
         u_fastTotal = u_fastTotal + inReal(u_i)
         u_fastTotal = u_fastTotal - inReal(u_fastTrailing)
         u_fastTrailing = u_fastTrailing + 1
      end do
      u_outIdx = 0
      do u_i = u_slowStart, endIdx
         u_fastTotal = u_fastTotal + inReal(u_i)
         u_fastValue = u_fastTotal
         u_fastTotal = u_fastTotal - inReal(u_fastTrailing)
         u_fastTrailing = u_fastTrailing + 1
         u_slowTotal = u_slowTotal + inReal(u_i)
         u_slowValue = u_slowTotal
         u_slowTotal = u_slowTotal - inReal(u_slowTrailing)
         u_slowTrailing = u_slowTrailing + 1
         outReal(u_outIdx) = (u_fastValue / real(optInFastPeriod, dp)) - (u_slowValue / real(optInSlowPeriod, dp))
         u_outIdx = u_outIdx + 1
      end do
      outBegIdx = u_slowStart
      outNBElement = u_outIdx
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInMAType == TA_MAType_EMA) then
      if (optInSlowPeriod < optInFastPeriod) then
         tempInteger = optInSlowPeriod
         optInSlowPeriod = optInFastPeriod
         optInFastPeriod = tempInteger
      end if
      u_eFastBeta = real((optInFastPeriod - 1), dp) / real((optInFastPeriod + 1), dp)
      u_eFastK = 1.0_dp - u_eFastBeta
      if (u_eFastBeta < 0.5_dp) then
         u_eFastBeta = 1.0_dp - u_eFastK
      end if
      u_eSlowBeta = real((optInSlowPeriod - 1), dp) / real((optInSlowPeriod + 1), dp)
      u_eSlowK = 1.0_dp - u_eSlowBeta
      if (u_eSlowBeta < 0.5_dp) then
         u_eSlowBeta = 1.0_dp - u_eSlowK
      end if
      u_eFastToday = TA_EMA_Lookback(optInFastPeriod)
      if (u_eFastToday < startIdx) then
         u_eFastToday = startIdx
      end if
      u_eFastToday = u_eFastToday - TA_EMA_Lookback(optInFastPeriod)
      u_eSlowStart = TA_EMA_Lookback(optInSlowPeriod)
      if (u_eSlowStart < startIdx) then
         u_eSlowStart = startIdx
      end if
      u_eSlowToday = u_eSlowStart - TA_EMA_Lookback(optInSlowPeriod)
      if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
         u_eFast = inReal(0)
         u_eSlow = inReal(0)
         u_eToday = 1
         do while (u_eToday <= u_eSlowStart)
            u_eX = inReal(u_eToday)
            u_eToday = u_eToday + 1
            u_eFast = ieee_fma(u_eFastBeta, u_eFast, (u_eFastK * u_eX))
            u_eSlow = ieee_fma(u_eSlowBeta, u_eSlow, (u_eSlowK * u_eX))
         end do
      else
         u_eFast = 0.0_dp
         do u_eN = 0, optInFastPeriod - 1
            u_eFast = u_eFast + inReal(u_eFastToday)
            u_eFastToday = u_eFastToday + 1
         end do
         u_eFast = u_eFast / optInFastPeriod
         do while (u_eFastToday <= u_eSlowStart)
            u_eFast = ieee_fma(u_eFastBeta, u_eFast, (u_eFastK * inReal(u_eFastToday)))
            u_eFastToday = u_eFastToday + 1
         end do
         u_eSlow = 0.0_dp
         do u_eN = 0, optInSlowPeriod - 1
            u_eSlow = u_eSlow + inReal(u_eSlowToday)
            u_eSlowToday = u_eSlowToday + 1
         end do
         u_eSlow = u_eSlow / optInSlowPeriod
         do while (u_eSlowToday <= u_eSlowStart)
            u_eSlow = ieee_fma(u_eSlowBeta, u_eSlow, (u_eSlowK * inReal(u_eSlowToday)))
            u_eSlowToday = u_eSlowToday + 1
         end do
      end if
      u_eOutIdx = 0
      outReal(u_eOutIdx) = u_eFast - u_eSlow
      u_eOutIdx = u_eOutIdx + 1
      u_eToday = u_eSlowStart + 1
      do while (u_eToday <= endIdx)
         u_eX = inReal(u_eToday)
         u_eToday = u_eToday + 1
         u_eFast = ieee_fma(u_eFastBeta, u_eFast, (u_eFastK * u_eX))
         u_eSlow = ieee_fma(u_eSlowBeta, u_eSlow, (u_eSlowK * u_eX))
         outReal(u_eOutIdx) = u_eFast - u_eSlow
         u_eOutIdx = u_eOutIdx + 1
      end do
      outBegIdx = u_eSlowStart
      outNBElement = u_eOutIdx
      ta_ret = TA_SUCCESS
      return
   end if
   if (allocated(tempBuffer)) deallocate (tempBuffer)
   allocate (tempBuffer(0:((endIdx - startIdx) + 1) - 1))
   if (.not. allocated(tempBuffer)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   if (optInSlowPeriod < optInFastPeriod) then
      tempInteger = optInSlowPeriod
      optInSlowPeriod = optInFastPeriod
      optInFastPeriod = tempInteger
   end if
   retCode = TA_MA(startIdx, endIdx, inReal, optInFastPeriod, optInMAType, fastBeg, fastNb, tempBuffer)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempBuffer)) deallocate (tempBuffer)
      ta_ret = retCode
      return
   end if
   retCode = TA_MA(startIdx, endIdx, inReal, optInSlowPeriod, optInMAType, outBegIdx, outNBElement, outReal)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempBuffer)) deallocate (tempBuffer)
      ta_ret = retCode
      return
   end if
   offset = fastNb - outNBElement
   do i = 0, outNBElement - 1
      outReal(i) = tempBuffer((i + offset)) - outReal(i)
   end do
   if (allocated(tempBuffer)) deallocate (tempBuffer)
   ta_ret = TA_SUCCESS
   return
end function TA_APO

end module ta_func_apo
