!> Derivative Oscillator (Momentum Indicators): TA-Lib's TA_DOSC,
!> translated from its C source (src/ta_func/ta_DOSC.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_dosc
use ta_common
use ta_defs
use ta_func_ema
use ta_func_rsi
use ta_func_sma
implicit none
private
public :: TA_DOSC_Lookback, TA_DOSC

contains

integer function TA_DOSC_Lookback(optInTimePeriod, optInFirstPeriod, optInSecondPeriod, optInSignalPeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   integer, value :: optInFirstPeriod
   integer, value :: optInSecondPeriod
   integer, value :: optInSignalPeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInFirstPeriod == TA_INTEGER_DEFAULT) then
      optInFirstPeriod = 5
   else if ((optInFirstPeriod < 2) .or. (optInFirstPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSecondPeriod == TA_INTEGER_DEFAULT) then
      optInSecondPeriod = 3
   else if ((optInSecondPeriod < 2) .or. (optInSecondPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 2) .or. (optInSignalPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = ((TA_RSI_Lookback(optInTimePeriod) + TA_EMA_Lookback(optInFirstPeriod)) + TA_EMA_Lookback(optInSecondPeriod)) +  &
      TA_SMA_Lookback(optInSignalPeriod)
   return
end function TA_DOSC_Lookback

integer function TA_DOSC(startIdx, endIdx, inReal, optInTimePeriod, optInFirstPeriod, optInSecondPeriod, optInSignalPeriod,  &
   outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, value :: optInFirstPeriod
   integer, value :: optInSecondPeriod
   integer, value :: optInSignalPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: k1
   real(dp) :: beta1
   real(dp) :: k2
   real(dp) :: beta2
   real(dp) :: invPeriod
   real(dp) :: prevGain
   real(dp) :: prevLoss
   real(dp) :: prevValue
   real(dp) :: gainDelta
   real(dp) :: tempValue1
   real(dp) :: tempValue2
   real(dp) :: rsiValue
   real(dp) :: ema1
   real(dp) :: ema2
   real(dp) :: sum1
   real(dp) :: sum2
   real(dp) :: sumSignal
   integer :: lookbackTotal
   integer :: lookbackRSI
   integer :: lookbackEMA1
   integer :: lookbackEMA2
   integer :: skipRSI
   integer :: today
   integer :: i
   integer :: outIdx
   integer :: rsiBar
   integer :: nRsi
   integer :: n1
   integer :: n2
   real(dp) :: local_dsBuffer(0:32 - 1)
   real(dp), allocatable :: dsBuffer(:)
   integer :: dsBuffer_Idx
   integer :: maxIdx_dsBuffer
   ta_ret = 0
   if (allocated(dsBuffer)) deallocate (dsBuffer)
   allocate (dsBuffer(0:(32) - 1))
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
   if (optInFirstPeriod == TA_INTEGER_DEFAULT) then
      optInFirstPeriod = 5
   else if ((optInFirstPeriod < 2) .or. (optInFirstPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSecondPeriod == TA_INTEGER_DEFAULT) then
      optInSecondPeriod = 3
   else if ((optInSecondPeriod < 2) .or. (optInSecondPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 2) .or. (optInSignalPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_DOSC_Lookback(optInTimePeriod, optInFirstPeriod, optInSecondPeriod, optInSignalPeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInSignalPeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 495
      return
   end if
   if (optInSignalPeriod > ((32))) then
      if (allocated(dsBuffer)) deallocate (dsBuffer)
      allocate (dsBuffer(0:optInSignalPeriod - 1))
      if (.not. allocated(dsBuffer)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(dsBuffer)) deallocate (dsBuffer)
      allocate (dsBuffer(0:(32) - 1))
   end if
   maxIdx_dsBuffer = optInSignalPeriod - 1
   dsBuffer_Idx = 0
   lookbackRSI = TA_RSI_Lookback(optInTimePeriod)
   lookbackEMA1 = TA_EMA_Lookback(optInFirstPeriod)
   lookbackEMA2 = TA_EMA_Lookback(optInSecondPeriod)
   skipRSI = lookbackRSI - optInTimePeriod
   beta1 = real((optInFirstPeriod - 1), dp) / real((optInFirstPeriod + 1), dp)
   k1 = 1.0_dp - beta1
   if (beta1 < 0.5_dp) then
      beta1 = 1.0_dp - k1
   end if
   beta2 = real((optInSecondPeriod - 1), dp) / real((optInSecondPeriod + 1), dp)
   k2 = 1.0_dp - beta2
   if (beta2 < 0.5_dp) then
      beta2 = 1.0_dp - k2
   end if
   ema1 = 0.0_dp
   ema2 = 0.0_dp
   sum1 = 0.0_dp
   sum2 = 0.0_dp
   sumSignal = 0.0_dp
   nRsi = 0
   invPeriod = 1.0_dp / real(optInTimePeriod, dp)
   today = startIdx - lookbackTotal
   rsiBar = today + optInTimePeriod
   prevValue = inReal(today)
   prevGain = 0.0_dp
   prevLoss = 0.0_dp
   today = today + 1
   do i = optInTimePeriod, 0 + 1, -1
      tempValue1 = inReal(today)
      today = today + 1
      tempValue2 = tempValue1 - prevValue
      prevValue = tempValue1
      gainDelta = merge(tempValue2, 0.0_dp, (tempValue2 > 0.0_dp))
      prevGain = prevGain + gainDelta
      prevLoss = prevLoss + (gainDelta - tempValue2)
   end do
   prevLoss = prevLoss * invPeriod
   prevGain = prevGain * invPeriod
   tempValue1 = prevGain + prevLoss
   if (tempValue1 >= 2.2250738585072014e-308_dp) then
      rsiValue = 100.0_dp * (prevGain / tempValue1)
   else
      rsiValue = 50.0_dp
   end if
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      do while (rsiBar < startIdx)
         if (nRsi >= skipRSI) then
            n1 = nRsi - skipRSI
            if (n1 == 0) then
               ema1 = rsiValue
            else
               ema1 = ieee_fma(beta1, ema1, (k1 * rsiValue))
            end if
            if (n1 >= lookbackEMA1) then
               n2 = n1 - lookbackEMA1
               if (n2 == 0) then
                  ema2 = ema1
               else
                  ema2 = ieee_fma(beta2, ema2, (k2 * ema1))
               end if
               if (n2 >= lookbackEMA2) then
                  dsBuffer(dsBuffer_Idx) = ema2
                  sumSignal = sumSignal + ema2
                  dsBuffer_Idx = dsBuffer_Idx + 1
                  if (dsBuffer_Idx > maxIdx_dsBuffer) then
                     dsBuffer_Idx = 0
                  end if
               end if
            end if
         end if
         nRsi = nRsi + 1
         tempValue1 = inReal(today)
         today = today + 1
         tempValue2 = tempValue1 - prevValue
         prevValue = tempValue1
         prevLoss = prevLoss * real((optInTimePeriod - 1), dp)
         prevGain = prevGain * real((optInTimePeriod - 1), dp)
         gainDelta = merge(tempValue2, 0.0_dp, (tempValue2 > 0.0_dp))
         prevGain = prevGain + gainDelta
         prevLoss = prevLoss + (gainDelta - tempValue2)
         prevLoss = prevLoss * invPeriod
         prevGain = prevGain * invPeriod
         tempValue1 = prevGain + prevLoss
         if (tempValue1 >= 2.2250738585072014e-308_dp) then
            rsiValue = 100.0_dp * (prevGain / tempValue1)
         else
            rsiValue = 50.0_dp
         end if
         rsiBar = rsiBar + 1
      end do
   else
      do while (rsiBar < startIdx)
         if (nRsi >= skipRSI) then
            n1 = nRsi - skipRSI
            if (n1 < optInFirstPeriod) then
               sum1 = sum1 + rsiValue
               if (n1 == (optInFirstPeriod - 1)) then
                  ema1 = sum1 / optInFirstPeriod
               end if
            else
               ema1 = ieee_fma(beta1, ema1, (k1 * rsiValue))
            end if
            if (n1 >= lookbackEMA1) then
               n2 = n1 - lookbackEMA1
               if (n2 < optInSecondPeriod) then
                  sum2 = sum2 + ema1
                  if (n2 == (optInSecondPeriod - 1)) then
                     ema2 = sum2 / optInSecondPeriod
                  end if
               else
                  ema2 = ieee_fma(beta2, ema2, (k2 * ema1))
               end if
               if (n2 >= lookbackEMA2) then
                  dsBuffer(dsBuffer_Idx) = ema2
                  sumSignal = sumSignal + ema2
                  dsBuffer_Idx = dsBuffer_Idx + 1
                  if (dsBuffer_Idx > maxIdx_dsBuffer) then
                     dsBuffer_Idx = 0
                  end if
               end if
            end if
         end if
         nRsi = nRsi + 1
         tempValue1 = inReal(today)
         today = today + 1
         tempValue2 = tempValue1 - prevValue
         prevValue = tempValue1
         prevLoss = prevLoss * real((optInTimePeriod - 1), dp)
         prevGain = prevGain * real((optInTimePeriod - 1), dp)
         gainDelta = merge(tempValue2, 0.0_dp, (tempValue2 > 0.0_dp))
         prevGain = prevGain + gainDelta
         prevLoss = prevLoss + (gainDelta - tempValue2)
         prevLoss = prevLoss * invPeriod
         prevGain = prevGain * invPeriod
         tempValue1 = prevGain + prevLoss
         if (tempValue1 >= 2.2250738585072014e-308_dp) then
            rsiValue = 100.0_dp * (prevGain / tempValue1)
         else
            rsiValue = 50.0_dp
         end if
         rsiBar = rsiBar + 1
      end do
   end if
   ema1 = ieee_fma(beta1, ema1, (k1 * rsiValue))
   ema2 = ieee_fma(beta2, ema2, (k2 * ema1))
   dsBuffer(dsBuffer_Idx) = ema2
   sumSignal = sumSignal + ema2
   outReal(0) = ema2 - (sumSignal / real(optInSignalPeriod, dp))
   outIdx = 1
   dsBuffer_Idx = dsBuffer_Idx + 1
   if (dsBuffer_Idx > maxIdx_dsBuffer) then
      dsBuffer_Idx = 0
   end if
   sumSignal = sumSignal - dsBuffer(dsBuffer_Idx)
   do while (today <= endIdx)
      tempValue1 = inReal(today)
      today = today + 1
      tempValue2 = tempValue1 - prevValue
      prevValue = tempValue1
      prevLoss = prevLoss * real((optInTimePeriod - 1), dp)
      prevGain = prevGain * real((optInTimePeriod - 1), dp)
      gainDelta = merge(tempValue2, 0.0_dp, (tempValue2 > 0.0_dp))
      prevGain = prevGain + gainDelta
      prevLoss = prevLoss + (gainDelta - tempValue2)
      prevLoss = prevLoss * invPeriod
      prevGain = prevGain * invPeriod
      tempValue1 = prevGain + prevLoss
      if (tempValue1 >= 2.2250738585072014e-308_dp) then
         rsiValue = 100.0_dp * (prevGain / tempValue1)
      else
         rsiValue = 50.0_dp
      end if
      ema1 = ieee_fma(beta1, ema1, (k1 * rsiValue))
      ema2 = ieee_fma(beta2, ema2, (k2 * ema1))
      dsBuffer(dsBuffer_Idx) = ema2
      sumSignal = sumSignal + ema2
      outReal(outIdx) = ema2 - (sumSignal / real(optInSignalPeriod, dp))
      outIdx = outIdx + 1
      dsBuffer_Idx = dsBuffer_Idx + 1
      if (dsBuffer_Idx > maxIdx_dsBuffer) then
         dsBuffer_Idx = 0
      end if
      sumSignal = sumSignal - dsBuffer(dsBuffer_Idx)
   end do
   if (allocated(dsBuffer)) then
      if (allocated(dsBuffer)) deallocate (dsBuffer)
      if (allocated(dsBuffer)) deallocate (dsBuffer)
      allocate (dsBuffer(0:(32) - 1))
   end if
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_DOSC

end module ta_func_dosc
