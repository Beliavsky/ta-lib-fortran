!> True Strength Index (Momentum Indicators): TA-Lib's TA_TSI,
!> translated from its C source (src/ta_func/ta_TSI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_tsi
use ta_common
use ta_defs
use ta_func_ema
implicit none
private
public :: TA_TSI_Lookback, TA_TSI

contains

integer function TA_TSI_Lookback(optInFirstPeriod, optInSecondPeriod) result(ta_ret)
   integer, value :: optInFirstPeriod
   integer, value :: optInSecondPeriod
   ta_ret = 0
   if (optInFirstPeriod == TA_INTEGER_DEFAULT) then
      optInFirstPeriod = 25
   else if ((optInFirstPeriod < 2) .or. (optInFirstPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSecondPeriod == TA_INTEGER_DEFAULT) then
      optInSecondPeriod = 13
   else if ((optInSecondPeriod < 2) .or. (optInSecondPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = (1 + TA_EMA_Lookback(optInFirstPeriod)) + TA_EMA_Lookback(optInSecondPeriod)
   return
end function TA_TSI_Lookback

integer function TA_TSI(startIdx, endIdx, inReal, optInFirstPeriod, optInSecondPeriod, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInFirstPeriod
   integer, value :: optInSecondPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: kFirst
   real(dp) :: kSecond
   real(dp) :: betaFirst
   real(dp) :: betaSecond
   real(dp) :: emaFirstNum
   real(dp) :: emaFirstDen
   real(dp) :: emaSecondNum
   real(dp) :: emaSecondDen
   real(dp) :: sumFirstNum
   real(dp) :: sumFirstDen
   real(dp) :: sumSecondNum
   real(dp) :: sumSecondDen
   real(dp) :: prevClose
   real(dp) :: mom
   real(dp) :: absMom
   real(dp) :: tsiValue
   integer :: lookbackTotal
   integer :: lookbackFirst
   integer :: today
   integer :: outIdx
   integer :: nBar
   integer :: nSecond
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInFirstPeriod == TA_INTEGER_DEFAULT) then
      optInFirstPeriod = 25
   else if ((optInFirstPeriod < 2) .or. (optInFirstPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSecondPeriod == TA_INTEGER_DEFAULT) then
      optInSecondPeriod = 13
   else if ((optInSecondPeriod < 2) .or. (optInSecondPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_TSI_Lookback(optInFirstPeriod, optInSecondPeriod)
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
   betaFirst = real((optInFirstPeriod - 1), dp) / real((optInFirstPeriod + 1), dp)
   kFirst = 1.0_dp - betaFirst
   if (betaFirst < 0.5_dp) then
      betaFirst = 1.0_dp - kFirst
   end if
   betaSecond = real((optInSecondPeriod - 1), dp) / real((optInSecondPeriod + 1), dp)
   kSecond = 1.0_dp - betaSecond
   if (betaSecond < 0.5_dp) then
      betaSecond = 1.0_dp - kSecond
   end if
   lookbackFirst = TA_EMA_Lookback(optInFirstPeriod)
   emaFirstNum = 0.0_dp
   emaFirstDen = 0.0_dp
   emaSecondNum = 0.0_dp
   emaSecondDen = 0.0_dp
   sumFirstNum = 0.0_dp
   sumFirstDen = 0.0_dp
   sumSecondNum = 0.0_dp
   sumSecondDen = 0.0_dp
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      prevClose = inReal(0)
      today = 1
      nBar = 0
      do while (today <= startIdx)
         mom = inReal(today) - prevClose
         prevClose = inReal(today)
         absMom = abs(mom)
         if (nBar == 0) then
            emaFirstNum = mom
            emaFirstDen = absMom
         else
            emaFirstNum = ieee_fma(betaFirst, emaFirstNum, (kFirst * mom))
            emaFirstDen = ieee_fma(betaFirst, emaFirstDen, (kFirst * absMom))
         end if
         if (nBar >= ((startIdx - lookbackTotal) + lookbackFirst)) then
            if (nBar == ((startIdx - lookbackTotal) + lookbackFirst)) then
               emaSecondNum = emaFirstNum
               emaSecondDen = emaFirstDen
            else
               emaSecondNum = ieee_fma(betaSecond, emaSecondNum, (kSecond * emaFirstNum))
               emaSecondDen = ieee_fma(betaSecond, emaSecondDen, (kSecond * emaFirstDen))
            end if
         end if
         nBar = nBar + 1
         today = today + 1
      end do
   else
      today = (startIdx - lookbackTotal) + 1
      prevClose = inReal((today - 1))
      nBar = 0
      do while (today <= startIdx)
         mom = inReal(today) - prevClose
         prevClose = inReal(today)
         absMom = abs(mom)
         if (nBar < optInFirstPeriod) then
            sumFirstNum = sumFirstNum + mom
            sumFirstDen = sumFirstDen + absMom
            if (nBar == (optInFirstPeriod - 1)) then
               emaFirstNum = sumFirstNum / optInFirstPeriod
               emaFirstDen = sumFirstDen / optInFirstPeriod
            end if
         else
            emaFirstNum = ieee_fma(betaFirst, emaFirstNum, (kFirst * mom))
            emaFirstDen = ieee_fma(betaFirst, emaFirstDen, (kFirst * absMom))
         end if
         if (nBar >= lookbackFirst) then
            nSecond = nBar - lookbackFirst
            if (nSecond < optInSecondPeriod) then
               sumSecondNum = sumSecondNum + emaFirstNum
               sumSecondDen = sumSecondDen + emaFirstDen
               if (nSecond == (optInSecondPeriod - 1)) then
                  emaSecondNum = sumSecondNum / optInSecondPeriod
                  emaSecondDen = sumSecondDen / optInSecondPeriod
               end if
            else
               emaSecondNum = ieee_fma(betaSecond, emaSecondNum, (kSecond * emaFirstNum))
               emaSecondDen = ieee_fma(betaSecond, emaSecondDen, (kSecond * emaFirstDen))
            end if
         end if
         nBar = nBar + 1
         today = today + 1
      end do
   end if
   if (emaSecondDen >= 2.2250738585072014e-308_dp) then
      tsiValue = (100.0_dp * emaSecondNum) / emaSecondDen
   else
      tsiValue = 0.0_dp
   end if
   outReal(0) = tsiValue
   outIdx = 1
   do while (today <= endIdx)
      mom = inReal(today) - prevClose
      prevClose = inReal(today)
      absMom = abs(mom)
      emaFirstNum = ieee_fma(betaFirst, emaFirstNum, (kFirst * mom))
      emaFirstDen = ieee_fma(betaFirst, emaFirstDen, (kFirst * absMom))
      emaSecondNum = ieee_fma(betaSecond, emaSecondNum, (kSecond * emaFirstNum))
      emaSecondDen = ieee_fma(betaSecond, emaSecondDen, (kSecond * emaFirstDen))
      if (emaSecondDen >= 2.2250738585072014e-308_dp) then
         tsiValue = (100.0_dp * emaSecondNum) / emaSecondDen
      else
         tsiValue = 0.0_dp
      end if
      outReal(outIdx) = tsiValue
      outIdx = outIdx + 1
      today = today + 1
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_TSI

end module ta_func_tsi
