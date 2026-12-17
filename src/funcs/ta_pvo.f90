!> Percentage Volume Oscillator (Volume Indicators): TA-Lib's TA_PVO,
!> translated from its C source (src/ta_func/ta_PVO.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_pvo
use ta_common
use ta_defs
use ta_func_ema
use ta_func_ma
implicit none
private
public :: TA_PVO_Lookback, TA_PVO

contains

integer function TA_PVO_Lookback(optInFastPeriod, optInSlowPeriod, optInMAType) result(ta_ret)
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
end function TA_PVO_Lookback

integer function TA_PVO(startIdx, endIdx, inVolume, optInFastPeriod, optInSlowPeriod, optInMAType, outBegIdx, outNBElement,  &
   outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inVolume(0:)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInMAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp), allocatable :: tempBuffer(:)
   integer :: retCode
   real(dp) :: tempReal
   integer :: tempInteger
   integer :: fastBeg
   integer :: fastNb
   integer :: offset
   integer :: slowLookback
   integer :: windowed
   integer :: zeroRun
   integer :: i
   real(dp) :: u_fastTotal
   real(dp) :: u_slowTotal
   real(dp) :: u_fastValue
   real(dp) :: u_slowValue
   real(dp) :: u_slowMA
   integer :: u_i
   integer :: u_j
   integer :: u_outIdx
   integer :: u_fastStart
   integer :: u_slowStart
   integer :: u_fastTrailing
   integer :: u_slowTrailing
   integer :: u_slowLookback
   integer :: u_zeroRun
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
         u_fastTotal = u_fastTotal + inVolume(u_j)
      end do
      u_slowLookback = optInSlowPeriod - 1
      u_zeroRun = 0
      u_slowTrailing = u_slowStart - u_slowLookback
      u_slowTotal = 0.0_dp
      do u_j = u_slowTrailing, u_slowStart - 1
         u_slowTotal = u_slowTotal + inVolume(u_j)
         u_zeroRun = merge((u_zeroRun + 1), 0, (abs(inVolume(u_j)) <= 0.0_dp))
      end do
      do u_i = u_fastStart, u_slowStart - 1
         u_fastTotal = u_fastTotal + inVolume(u_i)
         u_fastTotal = u_fastTotal - inVolume(u_fastTrailing)
         u_fastTrailing = u_fastTrailing + 1
      end do
      u_outIdx = 0
      do u_i = u_slowStart, endIdx
         u_zeroRun = merge((u_zeroRun + 1), 0, (abs(inVolume(u_i)) <= 0.0_dp))
         u_fastTotal = u_fastTotal + inVolume(u_i)
         u_fastValue = u_fastTotal
         u_fastTotal = u_fastTotal - inVolume(u_fastTrailing)
         u_fastTrailing = u_fastTrailing + 1
         u_slowTotal = u_slowTotal + inVolume(u_i)
         u_slowValue = u_slowTotal
         u_slowTotal = u_slowTotal - inVolume(u_slowTrailing)
         u_slowTrailing = u_slowTrailing + 1
         u_slowMA = u_slowValue / real(optInSlowPeriod, dp)
         if (u_zeroRun > u_slowLookback) then
            u_zeroRun = u_slowLookback
            outReal(u_outIdx) = 0.0_dp
         else if (.not. (((-0.00000000000001_dp) < u_slowMA) .and. (u_slowMA < 0.00000000000001_dp))) then
            outReal(u_outIdx) = (((u_fastValue / real(optInFastPeriod, dp)) - u_slowMA) / u_slowMA) * 100.0_dp
         else
            outReal(u_outIdx) = 0.0_dp
         end if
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
         u_eFast = inVolume(0)
         u_eSlow = inVolume(0)
         u_eToday = 1
         do while (u_eToday <= u_eSlowStart)
            u_eX = inVolume(u_eToday)
            u_eToday = u_eToday + 1
            u_eFast = ieee_fma(u_eFastBeta, u_eFast, (u_eFastK * u_eX))
            u_eSlow = ieee_fma(u_eSlowBeta, u_eSlow, (u_eSlowK * u_eX))
         end do
      else
         u_eFast = 0.0_dp
         do u_eN = 0, optInFastPeriod - 1
            u_eFast = u_eFast + inVolume(u_eFastToday)
            u_eFastToday = u_eFastToday + 1
         end do
         u_eFast = u_eFast / optInFastPeriod
         do while (u_eFastToday <= u_eSlowStart)
            u_eFast = ieee_fma(u_eFastBeta, u_eFast, (u_eFastK * inVolume(u_eFastToday)))
            u_eFastToday = u_eFastToday + 1
         end do
         u_eSlow = 0.0_dp
         do u_eN = 0, optInSlowPeriod - 1
            u_eSlow = u_eSlow + inVolume(u_eSlowToday)
            u_eSlowToday = u_eSlowToday + 1
         end do
         u_eSlow = u_eSlow / optInSlowPeriod
         do while (u_eSlowToday <= u_eSlowStart)
            u_eSlow = ieee_fma(u_eSlowBeta, u_eSlow, (u_eSlowK * inVolume(u_eSlowToday)))
            u_eSlowToday = u_eSlowToday + 1
         end do
      end if
      u_eOutIdx = 0
      if (.not. (((-0.00000000000001_dp) < u_eSlow) .and. (u_eSlow < 0.00000000000001_dp))) then
         outReal(u_eOutIdx) = ((u_eFast - u_eSlow) / u_eSlow) * 100.0_dp
      else
         outReal(u_eOutIdx) = 0.0_dp
      end if
      u_eOutIdx = u_eOutIdx + 1
      u_eToday = u_eSlowStart + 1
      do while (u_eToday <= endIdx)
         u_eX = inVolume(u_eToday)
         u_eToday = u_eToday + 1
         u_eFast = ieee_fma(u_eFastBeta, u_eFast, (u_eFastK * u_eX))
         u_eSlow = ieee_fma(u_eSlowBeta, u_eSlow, (u_eSlowK * u_eX))
         if (.not. (((-0.00000000000001_dp) < u_eSlow) .and. (u_eSlow < 0.00000000000001_dp))) then
            outReal(u_eOutIdx) = ((u_eFast - u_eSlow) / u_eSlow) * 100.0_dp
         else
            outReal(u_eOutIdx) = 0.0_dp
         end if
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
   retCode = TA_MA(startIdx, endIdx, inVolume, optInFastPeriod, optInMAType, fastBeg, fastNb, tempBuffer)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempBuffer)) deallocate (tempBuffer)
      ta_ret = retCode
      return
   end if
   retCode = TA_MA(startIdx, endIdx, inVolume, optInSlowPeriod, optInMAType, outBegIdx, outNBElement, outReal)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempBuffer)) deallocate (tempBuffer)
      ta_ret = retCode
      return
   end if
   offset = fastNb - outNBElement
   slowLookback = TA_MA_Lookback(optInSlowPeriod, optInMAType)
   windowed = merge(1, 0, ((((optInMAType == TA_MAType_SMA) .or. (optInMAType == TA_MAType_WMA)) .or. (optInMAType ==  &
      TA_MAType_TRIMA)) .or. (optInMAType == TA_MAType_HMA)))
   zeroRun = 0
   do i = (outBegIdx - slowLookback), outBegIdx - 1
      zeroRun = merge((zeroRun + 1), 0, (abs(inVolume(i)) <= 0.0_dp))
   end do
   if (windowed /= 0) then
      do i = 0, outNBElement - 1
         zeroRun = merge((zeroRun + 1), 0, (abs(inVolume((outBegIdx + i))) <= 0.0_dp))
         tempReal = outReal(i)
         if (zeroRun > slowLookback) then
            zeroRun = slowLookback
            outReal(i) = 0.0_dp
         else if (.not. (((-0.00000000000001_dp) < tempReal) .and. (tempReal < 0.00000000000001_dp))) then
            outReal(i) = ((tempBuffer((i + offset)) - tempReal) / tempReal) * 100.0_dp
         else
            outReal(i) = 0.0_dp
         end if
      end do
   else
      do i = 0, outNBElement - 1
         tempReal = outReal(i)
         if (.not. (((-0.00000000000001_dp) < tempReal) .and. (tempReal < 0.00000000000001_dp))) then
            outReal(i) = ((tempBuffer((i + offset)) - tempReal) / tempReal) * 100.0_dp
         else
            outReal(i) = 0.0_dp
         end if
      end do
   end if
   if (allocated(tempBuffer)) deallocate (tempBuffer)
   ta_ret = TA_SUCCESS
   return
end function TA_PVO

end module ta_func_pvo
