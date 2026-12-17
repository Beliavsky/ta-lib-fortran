!> WaveTrend Oscillator (Momentum Indicators): TA-Lib's TA_WAVETREND,
!> translated from its C source (src/ta_func/ta_WAVETREND.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_wavetrend
use ta_common
use ta_defs
use ta_func_ema
use ta_func_sma
implicit none
private
public :: TA_WAVETREND_Lookback, TA_WAVETREND

contains

integer function TA_WAVETREND_Lookback(optInChannelPeriod, optInAveragePeriod, optInSignalPeriod) result(ta_ret)
   integer, value :: optInChannelPeriod
   integer, value :: optInAveragePeriod
   integer, value :: optInSignalPeriod
   ta_ret = 0
   if (optInChannelPeriod == TA_INTEGER_DEFAULT) then
      optInChannelPeriod = 10
   else if ((optInChannelPeriod < 2) .or. (optInChannelPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInAveragePeriod == TA_INTEGER_DEFAULT) then
      optInAveragePeriod = 21
   else if ((optInAveragePeriod < 1) .or. (optInAveragePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 4
   else if ((optInSignalPeriod < 1) .or. (optInSignalPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = ((TA_EMA_Lookback(optInChannelPeriod) + TA_EMA_Lookback(optInChannelPeriod)) + TA_EMA_Lookback(optInAveragePeriod)) +  &
      TA_SMA_Lookback(optInSignalPeriod)
   return
end function TA_WAVETREND_Lookback

integer function TA_WAVETREND(startIdx, endIdx, inHigh, inLow, inClose, optInChannelPeriod, optInAveragePeriod, optInSignalPeriod, &
   outBegIdx, outNBElement, outWT1, outWT2) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInChannelPeriod
   integer, value :: optInAveragePeriod
   integer, value :: optInSignalPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outWT1(0:)
   real(dp), intent(inout) :: outWT2(0:)
   real(dp) :: k1
   real(dp) :: beta1
   real(dp) :: k2
   real(dp) :: beta2
   real(dp) :: ap
   real(dp) :: esa
   real(dp) :: dev
   real(dp) :: d
   real(dp) :: ci
   real(dp) :: wt1
   real(dp) :: prevAp
   real(dp) :: prevEsa
   real(dp) :: num
   real(dp) :: scaledDev
   real(dp) :: sumEsa
   real(dp) :: sumD
   real(dp) :: sumCi
   real(dp) :: sumSignal
   integer :: lookbackTotal
   integer :: lookbackChannel
   integer :: lookbackAverage
   integer :: today
   integer :: outIdx
   integer :: nAp
   integer :: nDev
   integer :: nCi
   real(dp) :: local_wtBuffer(0:32 - 1)
   real(dp), allocatable :: wtBuffer(:)
   integer :: wtBuffer_Idx
   integer :: maxIdx_wtBuffer
   ta_ret = 0
   if (allocated(wtBuffer)) deallocate (wtBuffer)
   allocate (wtBuffer(0:(32) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInChannelPeriod == TA_INTEGER_DEFAULT) then
      optInChannelPeriod = 10
   else if ((optInChannelPeriod < 2) .or. (optInChannelPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInAveragePeriod == TA_INTEGER_DEFAULT) then
      optInAveragePeriod = 21
   else if ((optInAveragePeriod < 1) .or. (optInAveragePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 4
   else if ((optInSignalPeriod < 1) .or. (optInSignalPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_WAVETREND_Lookback(optInChannelPeriod, optInAveragePeriod, optInSignalPeriod)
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
      ta_ret = TA_INTERNAL_ERROR + 497
      return
   end if
   if (optInSignalPeriod > ((32))) then
      if (allocated(wtBuffer)) deallocate (wtBuffer)
      allocate (wtBuffer(0:optInSignalPeriod - 1))
      if (.not. allocated(wtBuffer)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(wtBuffer)) deallocate (wtBuffer)
      allocate (wtBuffer(0:(32) - 1))
   end if
   maxIdx_wtBuffer = optInSignalPeriod - 1
   wtBuffer_Idx = 0
   lookbackChannel = TA_EMA_Lookback(optInChannelPeriod)
   lookbackAverage = TA_EMA_Lookback(optInAveragePeriod)
   beta1 = real((optInChannelPeriod - 1), dp) / real((optInChannelPeriod + 1), dp)
   k1 = 1.0_dp - beta1
   if (beta1 < 0.5_dp) then
      beta1 = 1.0_dp - k1
   end if
   beta2 = real((optInAveragePeriod - 1), dp) / real((optInAveragePeriod + 1), dp)
   k2 = 1.0_dp - beta2
   if (beta2 < 0.5_dp) then
      beta2 = 1.0_dp - k2
   end if
   esa = 0.0_dp
   d = 0.0_dp
   ci = 0.0_dp
   wt1 = 0.0_dp
   sumEsa = 0.0_dp
   sumD = 0.0_dp
   sumCi = 0.0_dp
   sumSignal = 0.0_dp
   nAp = 0
   prevAp = 0.0_dp
   prevEsa = 0.0_dp
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      today = 0
      do while (today <= startIdx)
         ap = ((inHigh(today) + inLow(today)) + inClose(today)) / 3.0_dp
         if (nAp == 0) then
            esa = ap
         else
            esa = ieee_fma(beta1, esa, (k1 * ap))
         end if
         if (nAp >= ((startIdx - lookbackTotal) + lookbackChannel)) then
            num = ap - esa
            if ((ap == prevAp) .and. (esa == prevEsa)) then
               num = 0.0_dp
            end if
            dev = abs(num)
            if (nAp == ((startIdx - lookbackTotal) + lookbackChannel)) then
               d = dev
            else
               d = ieee_fma(beta1, d, (k1 * dev))
            end if
            if (nAp >= (((startIdx - lookbackTotal) + lookbackChannel) + lookbackChannel)) then
               scaledDev = 0.015_dp * d
               if (scaledDev > 0.0_dp) then
                  ci = num / scaledDev
               else
                  ci = 0.0_dp
               end if
               if (nAp == (((startIdx - lookbackTotal) + lookbackChannel) + lookbackChannel)) then
                  wt1 = ci
               else
                  wt1 = ieee_fma(beta2, wt1, (k2 * ci))
               end if
               if (nAp >= ((((startIdx - lookbackTotal) + lookbackChannel) + lookbackChannel) + lookbackAverage)) then
                  wtBuffer(wtBuffer_Idx) = wt1
                  sumSignal = sumSignal + wt1
                  wtBuffer_Idx = wtBuffer_Idx + 1
                  if (wtBuffer_Idx > maxIdx_wtBuffer) then
                     wtBuffer_Idx = 0
                  end if
               end if
            end if
         end if
         prevAp = ap
         prevEsa = esa
         nAp = nAp + 1
         today = today + 1
      end do
   else
      today = startIdx - lookbackTotal
      do while (today <= startIdx)
         ap = ((inHigh(today) + inLow(today)) + inClose(today)) / 3.0_dp
         if (nAp < optInChannelPeriod) then
            sumEsa = sumEsa + ap
            if (nAp == (optInChannelPeriod - 1)) then
               esa = sumEsa / optInChannelPeriod
            end if
         else
            esa = ieee_fma(beta1, esa, (k1 * ap))
         end if
         if (nAp >= lookbackChannel) then
            nDev = nAp - lookbackChannel
            num = ap - esa
            if (((nAp >= optInChannelPeriod) .and. (ap == prevAp)) .and. (esa == prevEsa)) then
               num = 0.0_dp
            end if
            dev = abs(num)
            if (nDev < optInChannelPeriod) then
               sumD = sumD + dev
               if (nDev == (optInChannelPeriod - 1)) then
                  d = sumD / optInChannelPeriod
               end if
            else
               d = ieee_fma(beta1, d, (k1 * dev))
            end if
            if (nDev >= lookbackChannel) then
               nCi = nDev - lookbackChannel
               scaledDev = 0.015_dp * d
               if (scaledDev > 0.0_dp) then
                  ci = num / scaledDev
               else
                  ci = 0.0_dp
               end if
               if (nCi < optInAveragePeriod) then
                  sumCi = sumCi + ci
                  if (nCi == (optInAveragePeriod - 1)) then
                     wt1 = sumCi / optInAveragePeriod
                  end if
               else
                  wt1 = ieee_fma(beta2, wt1, (k2 * ci))
               end if
               if (nCi >= lookbackAverage) then
                  wtBuffer(wtBuffer_Idx) = wt1
                  sumSignal = sumSignal + wt1
                  wtBuffer_Idx = wtBuffer_Idx + 1
                  if (wtBuffer_Idx > maxIdx_wtBuffer) then
                     wtBuffer_Idx = 0
                  end if
               end if
            end if
         end if
         prevAp = ap
         prevEsa = esa
         nAp = nAp + 1
         today = today + 1
      end do
   end if
   outWT1(0) = wt1
   outWT2(0) = sumSignal / real(optInSignalPeriod, dp)
   outIdx = 1
   sumSignal = sumSignal - wtBuffer(wtBuffer_Idx)
   do while (today <= endIdx)
      ap = ((inHigh(today) + inLow(today)) + inClose(today)) / 3.0_dp
      esa = ieee_fma(beta1, esa, (k1 * ap))
      num = ap - esa
      if ((ap == prevAp) .and. (esa == prevEsa)) then
         num = 0.0_dp
      end if
      dev = abs(num)
      d = ieee_fma(beta1, d, (k1 * dev))
      scaledDev = 0.015_dp * d
      if (scaledDev > 0.0_dp) then
         ci = num / scaledDev
      else
         ci = 0.0_dp
      end if
      wt1 = ieee_fma(beta2, wt1, (k2 * ci))
      wtBuffer(wtBuffer_Idx) = wt1
      sumSignal = sumSignal + wt1
      outWT1(outIdx) = wt1
      outWT2(outIdx) = sumSignal / real(optInSignalPeriod, dp)
      outIdx = outIdx + 1
      wtBuffer_Idx = wtBuffer_Idx + 1
      if (wtBuffer_Idx > maxIdx_wtBuffer) then
         wtBuffer_Idx = 0
      end if
      sumSignal = sumSignal - wtBuffer(wtBuffer_Idx)
      prevAp = ap
      prevEsa = esa
      today = today + 1
   end do
   if (allocated(wtBuffer)) then
      if (allocated(wtBuffer)) deallocate (wtBuffer)
      if (allocated(wtBuffer)) deallocate (wtBuffer)
      allocate (wtBuffer(0:(32) - 1))
   end if
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_WAVETREND

end module ta_func_wavetrend
