!> Stochastic Momentum Index (Momentum Indicators): TA-Lib's TA_SMI,
!> translated from its C source (src/ta_func/ta_SMI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_smi
use ta_common
use ta_defs
use ta_func_ema
implicit none
private
public :: TA_SMI_Lookback, TA_SMI

contains

integer function TA_SMI_Lookback(optInTimePeriod, optInFastPeriod, optInSlowPeriod, optInSignalPeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInSignalPeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 13
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 2
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 25
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 2) .or. (optInSignalPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = (((optInTimePeriod - 1) + TA_EMA_Lookback(optInSlowPeriod)) + TA_EMA_Lookback(optInFastPeriod)) +  &
      TA_EMA_Lookback(optInSignalPeriod)
   return
end function TA_SMI_Lookback

integer function TA_SMI(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, optInFastPeriod, optInSlowPeriod,  &
   optInSignalPeriod, outBegIdx, outNBElement, outSMI, outSMISignal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInSignalPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outSMI(0:)
   real(dp), intent(inout) :: outSMISignal(0:)
   real(dp) :: kSlow
   real(dp) :: kFast
   real(dp) :: kSignal
   real(dp) :: betaSlow
   real(dp) :: betaFast
   real(dp) :: betaSignal
   real(dp) :: highest
   real(dp) :: lowest
   real(dp) :: tmp
   real(dp) :: emaSlowNum
   real(dp) :: emaFastNum
   real(dp) :: emaSlowDen
   real(dp) :: emaFastDen
   real(dp) :: sumSlowNum
   real(dp) :: sumSlowDen
   real(dp) :: sumFastNum
   real(dp) :: sumFastDen
   real(dp) :: sumSignal
   real(dp) :: num
   real(dp) :: den
   real(dp) :: halfDen
   real(dp) :: smiValue
   real(dp) :: prevSignal
   integer :: lookbackTotal
   integer :: lookbackSlow
   integer :: lookbackFast
   integer :: today
   integer :: trailingIdx
   integer :: highestIdx
   integer :: lowestIdx
   integer :: i
   integer :: outIdx
   integer :: nBar
   integer :: nFast
   integer :: nSignal
   logical :: ta_cond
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
      optInTimePeriod = 13
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 2
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 25
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 2) .or. (optInSignalPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_SMI_Lookback(optInTimePeriod, optInFastPeriod, optInSlowPeriod, optInSignalPeriod)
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
   betaSlow = real((optInSlowPeriod - 1), dp) / real((optInSlowPeriod + 1), dp)
   kSlow = 1.0_dp - betaSlow
   if (betaSlow < 0.5_dp) then
      betaSlow = 1.0_dp - kSlow
   end if
   betaFast = real((optInFastPeriod - 1), dp) / real((optInFastPeriod + 1), dp)
   kFast = 1.0_dp - betaFast
   if (betaFast < 0.5_dp) then
      betaFast = 1.0_dp - kFast
   end if
   betaSignal = real((optInSignalPeriod - 1), dp) / real((optInSignalPeriod + 1), dp)
   kSignal = 1.0_dp - betaSignal
   if (betaSignal < 0.5_dp) then
      betaSignal = 1.0_dp - kSignal
   end if
   lookbackSlow = TA_EMA_Lookback(optInSlowPeriod)
   lookbackFast = TA_EMA_Lookback(optInFastPeriod)
   emaSlowNum = 0.0_dp
   emaSlowDen = 0.0_dp
   emaFastNum = 0.0_dp
   emaFastDen = 0.0_dp
   prevSignal = 0.0_dp
   smiValue = 0.0_dp
   sumSlowNum = 0.0_dp
   sumSlowDen = 0.0_dp
   sumFastNum = 0.0_dp
   sumFastDen = 0.0_dp
   sumSignal = 0.0_dp
   highest = 0.0_dp
   lowest = 0.0_dp
   highestIdx = -1
   lowestIdx = -1
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      trailingIdx = 0
      today = optInTimePeriod - 1
      nBar = 0
      do while (today <= startIdx)
         tmp = inLow(today)
         if (lowestIdx < trailingIdx) then
            lowestIdx = trailingIdx
            lowest = inLow(lowestIdx)
            i = lowestIdx
            do
               i = i + 1
               ta_cond = i <= today
               if (.not. ta_cond) exit
               tmp = inLow(i)
               if (tmp < lowest) then
                  lowestIdx = i
                  lowest = tmp
               end if
            end do
         else if (tmp <= lowest) then
            lowestIdx = today
            lowest = tmp
         end if
         tmp = inHigh(today)
         if (highestIdx < trailingIdx) then
            highestIdx = trailingIdx
            highest = inHigh(highestIdx)
            i = highestIdx
            do
               i = i + 1
               ta_cond = i <= today
               if (.not. ta_cond) exit
               tmp = inHigh(i)
               if (tmp > highest) then
                  highestIdx = i
                  highest = tmp
               end if
            end do
         else if (tmp >= highest) then
            highestIdx = today
            highest = tmp
         end if
         den = highest - lowest
         num = inClose(today) - ((highest + lowest) * 0.5_dp)
         if (nBar == 0) then
            emaSlowNum = num
            emaSlowDen = den
         else
            emaSlowNum = ieee_fma(betaSlow, emaSlowNum, (kSlow * num))
            emaSlowDen = ieee_fma(betaSlow, emaSlowDen, (kSlow * den))
         end if
         if (nBar >= ((startIdx - lookbackTotal) + lookbackSlow)) then
            if (nBar == ((startIdx - lookbackTotal) + lookbackSlow)) then
               emaFastNum = emaSlowNum
               emaFastDen = emaSlowDen
            else
               emaFastNum = ieee_fma(betaFast, emaFastNum, (kFast * emaSlowNum))
               emaFastDen = ieee_fma(betaFast, emaFastDen, (kFast * emaSlowDen))
            end if
         end if
         if (nBar >= (((startIdx - lookbackTotal) + lookbackSlow) + lookbackFast)) then
            halfDen = 0.5_dp * emaFastDen
            if (halfDen >= 2.2250738585072014e-308_dp) then
               smiValue = (100.0_dp * emaFastNum) / halfDen
            else
               smiValue = 0.0_dp
            end if
            if (nBar == (((startIdx - lookbackTotal) + lookbackSlow) + lookbackFast)) then
               prevSignal = smiValue
            else
               prevSignal = ieee_fma(betaSignal, prevSignal, (kSignal * smiValue))
            end if
         end if
         nBar = nBar + 1
         trailingIdx = trailingIdx + 1
         today = today + 1
      end do
   else
      trailingIdx = startIdx - lookbackTotal
      today = trailingIdx + (optInTimePeriod - 1)
      nBar = 0
      do while (today <= startIdx)
         tmp = inLow(today)
         if (lowestIdx < trailingIdx) then
            lowestIdx = trailingIdx
            lowest = inLow(lowestIdx)
            i = lowestIdx
            do
               i = i + 1
               ta_cond = i <= today
               if (.not. ta_cond) exit
               tmp = inLow(i)
               if (tmp < lowest) then
                  lowestIdx = i
                  lowest = tmp
               end if
            end do
         else if (tmp <= lowest) then
            lowestIdx = today
            lowest = tmp
         end if
         tmp = inHigh(today)
         if (highestIdx < trailingIdx) then
            highestIdx = trailingIdx
            highest = inHigh(highestIdx)
            i = highestIdx
            do
               i = i + 1
               ta_cond = i <= today
               if (.not. ta_cond) exit
               tmp = inHigh(i)
               if (tmp > highest) then
                  highestIdx = i
                  highest = tmp
               end if
            end do
         else if (tmp >= highest) then
            highestIdx = today
            highest = tmp
         end if
         den = highest - lowest
         num = inClose(today) - ((highest + lowest) * 0.5_dp)
         if (nBar < optInSlowPeriod) then
            sumSlowNum = sumSlowNum + num
            sumSlowDen = sumSlowDen + den
            if (nBar == (optInSlowPeriod - 1)) then
               emaSlowNum = sumSlowNum / optInSlowPeriod
               emaSlowDen = sumSlowDen / optInSlowPeriod
            end if
         else
            emaSlowNum = ieee_fma(betaSlow, emaSlowNum, (kSlow * num))
            emaSlowDen = ieee_fma(betaSlow, emaSlowDen, (kSlow * den))
         end if
         if (nBar >= lookbackSlow) then
            nFast = nBar - lookbackSlow
            if (nFast < optInFastPeriod) then
               sumFastNum = sumFastNum + emaSlowNum
               sumFastDen = sumFastDen + emaSlowDen
               if (nFast == (optInFastPeriod - 1)) then
                  emaFastNum = sumFastNum / optInFastPeriod
                  emaFastDen = sumFastDen / optInFastPeriod
               end if
            else
               emaFastNum = ieee_fma(betaFast, emaFastNum, (kFast * emaSlowNum))
               emaFastDen = ieee_fma(betaFast, emaFastDen, (kFast * emaSlowDen))
            end if
         end if
         if (nBar >= (lookbackSlow + lookbackFast)) then
            nSignal = (nBar - lookbackSlow) - lookbackFast
            halfDen = 0.5_dp * emaFastDen
            if (halfDen >= 2.2250738585072014e-308_dp) then
               smiValue = (100.0_dp * emaFastNum) / halfDen
            else
               smiValue = 0.0_dp
            end if
            if (nSignal < optInSignalPeriod) then
               sumSignal = sumSignal + smiValue
               if (nSignal == (optInSignalPeriod - 1)) then
                  prevSignal = sumSignal / optInSignalPeriod
               end if
            else
               prevSignal = ieee_fma(betaSignal, prevSignal, (kSignal * smiValue))
            end if
         end if
         nBar = nBar + 1
         trailingIdx = trailingIdx + 1
         today = today + 1
      end do
   end if
   outSMI(0) = smiValue
   outSMISignal(0) = prevSignal
   outIdx = 1
   do while (today <= endIdx)
      tmp = inLow(today)
      if (lowestIdx < trailingIdx) then
         lowestIdx = trailingIdx
         lowest = inLow(lowestIdx)
         i = lowestIdx
         do
            i = i + 1
            ta_cond = i <= today
            if (.not. ta_cond) exit
            tmp = inLow(i)
            if (tmp < lowest) then
               lowestIdx = i
               lowest = tmp
            end if
         end do
      else if (tmp <= lowest) then
         lowestIdx = today
         lowest = tmp
      end if
      tmp = inHigh(today)
      if (highestIdx < trailingIdx) then
         highestIdx = trailingIdx
         highest = inHigh(highestIdx)
         i = highestIdx
         do
            i = i + 1
            ta_cond = i <= today
            if (.not. ta_cond) exit
            tmp = inHigh(i)
            if (tmp > highest) then
               highestIdx = i
               highest = tmp
            end if
         end do
      else if (tmp >= highest) then
         highestIdx = today
         highest = tmp
      end if
      den = highest - lowest
      num = inClose(today) - ((highest + lowest) * 0.5_dp)
      emaSlowNum = ieee_fma(betaSlow, emaSlowNum, (kSlow * num))
      emaSlowDen = ieee_fma(betaSlow, emaSlowDen, (kSlow * den))
      emaFastNum = ieee_fma(betaFast, emaFastNum, (kFast * emaSlowNum))
      emaFastDen = ieee_fma(betaFast, emaFastDen, (kFast * emaSlowDen))
      halfDen = 0.5_dp * emaFastDen
      if (halfDen >= 2.2250738585072014e-308_dp) then
         smiValue = (100.0_dp * emaFastNum) / halfDen
      else
         smiValue = 0.0_dp
      end if
      prevSignal = ieee_fma(betaSignal, prevSignal, (kSignal * smiValue))
      outSMI(outIdx) = smiValue
      outSMISignal(outIdx) = prevSignal
      outIdx = outIdx + 1
      trailingIdx = trailingIdx + 1
      today = today + 1
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_SMI

end module ta_func_smi
