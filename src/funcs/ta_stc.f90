!> Schaff Trend Cycle (Momentum Indicators): TA-Lib's TA_STC,
!> translated from its C source (src/ta_func/ta_STC.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_stc
use ta_common
use ta_defs
use ta_func_ema
implicit none
private
public :: TA_STC_Lookback, TA_STC

contains

integer function TA_STC_Lookback(optInFastPeriod, optInSlowPeriod, optInCyclePeriod) result(ta_ret)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInCyclePeriod
   integer :: tempInteger
   ta_ret = 0
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 23
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 50
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInCyclePeriod == TA_INTEGER_DEFAULT) then
      optInCyclePeriod = 10
   else if ((optInCyclePeriod < 2) .or. (optInCyclePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSlowPeriod < optInFastPeriod) then
      tempInteger = optInSlowPeriod
      optInSlowPeriod = optInFastPeriod
      optInFastPeriod = tempInteger
   end if
   ta_ret = (TA_EMA_Lookback(optInSlowPeriod) + (2 * (optInCyclePeriod - 1))) + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_STC), &
      merge(((((5 * 10) + 1) / 2) + (3 * (optInSlowPeriod + 1))), ((((5 * 19) + 1) / 2) + (3 * (optInSlowPeriod + 1))),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_STC) == (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_STC) <=  &
      100000000))
   return
end function TA_STC_Lookback

integer function TA_STC(startIdx, endIdx, inReal, optInFastPeriod, optInSlowPeriod, optInCyclePeriod, outBegIdx, outNBElement,  &
   outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInFastPeriod
   integer, value :: optInSlowPeriod
   integer, value :: optInCyclePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: local_lineRing(0:30 - 1)
   real(dp), allocatable :: lineRing(:)
   integer :: lineRing_Idx
   integer :: maxIdx_lineRing
   real(dp) :: local_lineSufHi(0:30 - 1)
   real(dp), allocatable :: lineSufHi(:)
   real(dp) :: local_lineSufLo(0:30 - 1)
   real(dp), allocatable :: lineSufLo(:)
   real(dp) :: local_pfRing(0:30 - 1)
   real(dp), allocatable :: pfRing(:)
   integer :: pfRing_Idx
   integer :: maxIdx_pfRing
   real(dp) :: local_pfSufHi(0:30 - 1)
   real(dp), allocatable :: pfSufHi(:)
   real(dp) :: local_pfSufLo(0:30 - 1)
   real(dp), allocatable :: pfSufLo(:)
   real(dp) :: prevFast
   real(dp) :: prevSlow
   real(dp) :: fastK
   real(dp) :: slowK
   real(dp) :: tempReal
   real(dp) :: lineValue
   real(dp) :: fastBeta
   real(dp) :: slowBeta
   real(dp) :: lowest
   real(dp) :: highest
   real(dp) :: range
   real(dp) :: frac1
   real(dp) :: frac2
   real(dp) :: pf
   real(dp) :: pff
   real(dp) :: lineHi
   real(dp) :: lineLo
   real(dp) :: pfHi
   real(dp) :: pfLo
   real(dp) :: sufHi
   real(dp) :: sufLo
   integer :: i
   integer :: today
   integer :: fastToday
   integer :: lineStart
   integer :: outIdx
   integer :: tempInteger
   integer :: lookbackTotal
   integer :: lookbackSlow
   integer :: lastIdx
   integer :: nLine
   integer :: nPF
   logical :: ta_cond
   ta_ret = 0
   if (allocated(lineRing)) deallocate (lineRing)
   allocate (lineRing(0:(30) - 1))
   if (allocated(lineSufHi)) deallocate (lineSufHi)
   allocate (lineSufHi(0:(30) - 1))
   if (allocated(lineSufLo)) deallocate (lineSufLo)
   allocate (lineSufLo(0:(30) - 1))
   if (allocated(pfRing)) deallocate (pfRing)
   allocate (pfRing(0:(30) - 1))
   if (allocated(pfSufHi)) deallocate (pfSufHi)
   allocate (pfSufHi(0:(30) - 1))
   if (allocated(pfSufLo)) deallocate (pfSufLo)
   allocate (pfSufLo(0:(30) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInFastPeriod == TA_INTEGER_DEFAULT) then
      optInFastPeriod = 23
   else if ((optInFastPeriod < 2) .or. (optInFastPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowPeriod == TA_INTEGER_DEFAULT) then
      optInSlowPeriod = 50
   else if ((optInSlowPeriod < 2) .or. (optInSlowPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInCyclePeriod == TA_INTEGER_DEFAULT) then
      optInCyclePeriod = 10
   else if ((optInCyclePeriod < 2) .or. (optInCyclePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowPeriod < optInFastPeriod) then
      tempInteger = optInSlowPeriod
      optInSlowPeriod = optInFastPeriod
      optInFastPeriod = tempInteger
   end if
   lookbackTotal = TA_STC_Lookback(optInFastPeriod, optInSlowPeriod, optInCyclePeriod)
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
   fastBeta = real((optInFastPeriod - 1), dp) / real((optInFastPeriod + 1), dp)
   fastK = 1.0_dp - fastBeta
   if (fastBeta < 0.5_dp) then
      fastBeta = 1.0_dp - fastK
   end if
   slowBeta = real((optInSlowPeriod - 1), dp) / real((optInSlowPeriod + 1), dp)
   slowK = 1.0_dp - slowBeta
   if (slowBeta < 0.5_dp) then
      slowBeta = 1.0_dp - slowK
   end if
   if (optInCyclePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 462
      return
   end if
   if (optInCyclePeriod > ((30))) then
      if (allocated(lineRing)) deallocate (lineRing)
      allocate (lineRing(0:optInCyclePeriod - 1))
      if (.not. allocated(lineRing)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(lineRing)) deallocate (lineRing)
      allocate (lineRing(0:(30) - 1))
   end if
   maxIdx_lineRing = optInCyclePeriod - 1
   lineRing_Idx = 0
   if (optInCyclePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 463
      return
   end if
   if (optInCyclePeriod > ((30))) then
      if (allocated(lineSufHi)) deallocate (lineSufHi)
      allocate (lineSufHi(0:optInCyclePeriod - 1))
      if (.not. allocated(lineSufHi)) then
         if (allocated(lineRing)) then
            if (allocated(lineRing)) deallocate (lineRing)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(lineSufHi)) deallocate (lineSufHi)
      allocate (lineSufHi(0:(30) - 1))
   end if
   if (optInCyclePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 464
      return
   end if
   if (optInCyclePeriod > ((30))) then
      if (allocated(lineSufLo)) deallocate (lineSufLo)
      allocate (lineSufLo(0:optInCyclePeriod - 1))
      if (.not. allocated(lineSufLo)) then
         if (allocated(lineRing)) then
            if (allocated(lineRing)) deallocate (lineRing)
         end if
         if (allocated(lineSufHi)) then
            if (allocated(lineSufHi)) deallocate (lineSufHi)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(lineSufLo)) deallocate (lineSufLo)
      allocate (lineSufLo(0:(30) - 1))
   end if
   if (optInCyclePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 465
      return
   end if
   if (optInCyclePeriod > ((30))) then
      if (allocated(pfRing)) deallocate (pfRing)
      allocate (pfRing(0:optInCyclePeriod - 1))
      if (.not. allocated(pfRing)) then
         if (allocated(lineRing)) then
            if (allocated(lineRing)) deallocate (lineRing)
         end if
         if (allocated(lineSufHi)) then
            if (allocated(lineSufHi)) deallocate (lineSufHi)
         end if
         if (allocated(lineSufLo)) then
            if (allocated(lineSufLo)) deallocate (lineSufLo)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(pfRing)) deallocate (pfRing)
      allocate (pfRing(0:(30) - 1))
   end if
   maxIdx_pfRing = optInCyclePeriod - 1
   pfRing_Idx = 0
   if (optInCyclePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 466
      return
   end if
   if (optInCyclePeriod > ((30))) then
      if (allocated(pfSufHi)) deallocate (pfSufHi)
      allocate (pfSufHi(0:optInCyclePeriod - 1))
      if (.not. allocated(pfSufHi)) then
         if (allocated(lineRing)) then
            if (allocated(lineRing)) deallocate (lineRing)
         end if
         if (allocated(lineSufHi)) then
            if (allocated(lineSufHi)) deallocate (lineSufHi)
         end if
         if (allocated(lineSufLo)) then
            if (allocated(lineSufLo)) deallocate (lineSufLo)
         end if
         if (allocated(pfRing)) then
            if (allocated(pfRing)) deallocate (pfRing)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(pfSufHi)) deallocate (pfSufHi)
      allocate (pfSufHi(0:(30) - 1))
   end if
   if (optInCyclePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 467
      return
   end if
   if (optInCyclePeriod > ((30))) then
      if (allocated(pfSufLo)) deallocate (pfSufLo)
      allocate (pfSufLo(0:optInCyclePeriod - 1))
      if (.not. allocated(pfSufLo)) then
         if (allocated(lineRing)) then
            if (allocated(lineRing)) deallocate (lineRing)
         end if
         if (allocated(lineSufHi)) then
            if (allocated(lineSufHi)) deallocate (lineSufHi)
         end if
         if (allocated(lineSufLo)) then
            if (allocated(lineSufLo)) deallocate (lineSufLo)
         end if
         if (allocated(pfRing)) then
            if (allocated(pfRing)) deallocate (pfRing)
         end if
         if (allocated(pfSufHi)) then
            if (allocated(pfSufHi)) deallocate (pfSufHi)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(pfSufLo)) deallocate (pfSufLo)
      allocate (pfSufLo(0:(30) - 1))
   end if
   lastIdx = optInCyclePeriod - 1
   lookbackSlow = TA_EMA_Lookback(optInSlowPeriod)
   lineStart = startIdx - (lookbackTotal - lookbackSlow)
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      prevSlow = inReal(0)
      prevFast = inReal(0)
      today = 1
   else
      today = startIdx - lookbackTotal
      tempReal = 0.0_dp
      i = optInSlowPeriod
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         tempReal = tempReal + inReal(today)
         today = today + 1
      end do
      prevSlow = tempReal / optInSlowPeriod
      fastToday = (startIdx - lookbackTotal) + (lookbackSlow - TA_EMA_Lookback(optInFastPeriod))
      prevFast = 0.0_dp
      i = optInFastPeriod
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         prevFast = prevFast + inReal(fastToday)
         fastToday = fastToday + 1
      end do
      prevFast = prevFast / optInFastPeriod
      do while (today < fastToday)
         tempReal = inReal(today)
         today = today + 1
         prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
      end do
   end if
   do while (today <= lineStart)
      tempReal = inReal(today)
      today = today + 1
      prevFast = ieee_fma(fastBeta, prevFast, (fastK * tempReal))
      prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
   end do
   frac1 = 0.0_dp
   frac2 = 0.0_dp
   pf = 0.0_dp
   pff = 0.0_dp
   pfHi = 0.0_dp
   pfLo = 0.0_dp
   nPF = 0
   lineValue = prevFast - prevSlow
   lineRing(lineRing_Idx) = lineValue
   lineRing_Idx = lineRing_Idx + 1
   if (lineRing_Idx > maxIdx_lineRing) then
      lineRing_Idx = 0
   end if
   lineHi = lineValue
   lineLo = lineValue
   nLine = 1
   do while (today <= startIdx)
      tempReal = inReal(today)
      prevFast = ieee_fma(fastBeta, prevFast, (fastK * tempReal))
      prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
      lineValue = prevFast - prevSlow
      nLine = nLine + 1
      lineRing(lineRing_Idx) = lineValue
      if (lineRing_Idx == 0) then
         lineHi = lineValue
         lineLo = lineValue
      else
         if (lineValue > lineHi) then
            lineHi = lineValue
         end if
         if (lineValue < lineLo) then
            lineLo = lineValue
         end if
      end if
      highest = lineHi
      lowest = lineLo
      if ((nLine >= optInCyclePeriod) .and. (lineRing_Idx < lastIdx)) then
         tempReal = lineSufHi((lineRing_Idx + 1))
         if (tempReal > highest) then
            highest = tempReal
         end if
         tempReal = lineSufLo((lineRing_Idx + 1))
         if (tempReal < lowest) then
            lowest = tempReal
         end if
      end if
      lineRing_Idx = lineRing_Idx + 1
      if (lineRing_Idx > maxIdx_lineRing) then
         lineRing_Idx = 0
      end if
      if (lineRing_Idx == 0) then
         sufHi = lineRing(lastIdx)
         sufLo = sufHi
         lineSufHi(lastIdx) = sufHi
         lineSufLo(lastIdx) = sufLo
         i = lastIdx
         do while (i > 0)
            i = i - 1
            tempReal = lineRing(i)
            if (tempReal > sufHi) then
               sufHi = tempReal
            end if
            if (tempReal < sufLo) then
               sufLo = tempReal
            end if
            lineSufHi(i) = sufHi
            lineSufLo(i) = sufLo
         end do
      end if
      if (nLine >= optInCyclePeriod) then
         range = highest - lowest
         if (range > 0.0_dp) then
            frac1 = ((lineValue - lowest) / range) * 100.0_dp
         end if
         if (nPF == 0) then
            pf = frac1
         else
            pf = ieee_fma(0.5_dp, (frac1 - pf), pf)
         end if
         nPF = nPF + 1
         pfRing(pfRing_Idx) = pf
         if (pfRing_Idx == 0) then
            pfHi = pf
            pfLo = pf
         else
            if (pf > pfHi) then
               pfHi = pf
            end if
            if (pf < pfLo) then
               pfLo = pf
            end if
         end if
         highest = pfHi
         lowest = pfLo
         if ((nPF >= optInCyclePeriod) .and. (pfRing_Idx < lastIdx)) then
            tempReal = pfSufHi((pfRing_Idx + 1))
            if (tempReal > highest) then
               highest = tempReal
            end if
            tempReal = pfSufLo((pfRing_Idx + 1))
            if (tempReal < lowest) then
               lowest = tempReal
            end if
         end if
         pfRing_Idx = pfRing_Idx + 1
         if (pfRing_Idx > maxIdx_pfRing) then
            pfRing_Idx = 0
         end if
         if (pfRing_Idx == 0) then
            sufHi = pfRing(lastIdx)
            sufLo = sufHi
            pfSufHi(lastIdx) = sufHi
            pfSufLo(lastIdx) = sufLo
            i = lastIdx
            do while (i > 0)
               i = i - 1
               tempReal = pfRing(i)
               if (tempReal > sufHi) then
                  sufHi = tempReal
               end if
               if (tempReal < sufLo) then
                  sufLo = tempReal
               end if
               pfSufHi(i) = sufHi
               pfSufLo(i) = sufLo
            end do
         end if
         if (nPF >= optInCyclePeriod) then
            range = highest - lowest
            if (range > 0.0_dp) then
               frac2 = ((pf - lowest) / range) * 100.0_dp
            end if
            if (nPF == optInCyclePeriod) then
               pff = frac2
            else
               pff = ieee_fma(0.5_dp, (frac2 - pff), pff)
            end if
         end if
      end if
      today = today + 1
   end do
   outReal(0) = pff
   outIdx = 1
   do while (today <= endIdx)
      tempReal = inReal(today)
      prevFast = ieee_fma(fastBeta, prevFast, (fastK * tempReal))
      prevSlow = ieee_fma(slowBeta, prevSlow, (slowK * tempReal))
      lineValue = prevFast - prevSlow
      lineRing(lineRing_Idx) = lineValue
      if (lineRing_Idx == 0) then
         lineHi = lineValue
         lineLo = lineValue
      else
         if (lineValue > lineHi) then
            lineHi = lineValue
         end if
         if (lineValue < lineLo) then
            lineLo = lineValue
         end if
      end if
      highest = lineHi
      lowest = lineLo
      if (lineRing_Idx < lastIdx) then
         tempReal = lineSufHi((lineRing_Idx + 1))
         if (tempReal > highest) then
            highest = tempReal
         end if
         tempReal = lineSufLo((lineRing_Idx + 1))
         if (tempReal < lowest) then
            lowest = tempReal
         end if
      end if
      lineRing_Idx = lineRing_Idx + 1
      if (lineRing_Idx > maxIdx_lineRing) then
         lineRing_Idx = 0
      end if
      if (lineRing_Idx == 0) then
         sufHi = lineRing(lastIdx)
         sufLo = sufHi
         lineSufHi(lastIdx) = sufHi
         lineSufLo(lastIdx) = sufLo
         i = lastIdx
         do while (i > 0)
            i = i - 1
            tempReal = lineRing(i)
            if (tempReal > sufHi) then
               sufHi = tempReal
            end if
            if (tempReal < sufLo) then
               sufLo = tempReal
            end if
            lineSufHi(i) = sufHi
            lineSufLo(i) = sufLo
         end do
      end if
      range = highest - lowest
      if (range > 0.0_dp) then
         frac1 = ((lineValue - lowest) / range) * 100.0_dp
      end if
      pf = ieee_fma(0.5_dp, (frac1 - pf), pf)
      pfRing(pfRing_Idx) = pf
      if (pfRing_Idx == 0) then
         pfHi = pf
         pfLo = pf
      else
         if (pf > pfHi) then
            pfHi = pf
         end if
         if (pf < pfLo) then
            pfLo = pf
         end if
      end if
      highest = pfHi
      lowest = pfLo
      if (pfRing_Idx < lastIdx) then
         tempReal = pfSufHi((pfRing_Idx + 1))
         if (tempReal > highest) then
            highest = tempReal
         end if
         tempReal = pfSufLo((pfRing_Idx + 1))
         if (tempReal < lowest) then
            lowest = tempReal
         end if
      end if
      pfRing_Idx = pfRing_Idx + 1
      if (pfRing_Idx > maxIdx_pfRing) then
         pfRing_Idx = 0
      end if
      if (pfRing_Idx == 0) then
         sufHi = pfRing(lastIdx)
         sufLo = sufHi
         pfSufHi(lastIdx) = sufHi
         pfSufLo(lastIdx) = sufLo
         i = lastIdx
         do while (i > 0)
            i = i - 1
            tempReal = pfRing(i)
            if (tempReal > sufHi) then
               sufHi = tempReal
            end if
            if (tempReal < sufLo) then
               sufLo = tempReal
            end if
            pfSufHi(i) = sufHi
            pfSufLo(i) = sufLo
         end do
      end if
      range = highest - lowest
      if (range > 0.0_dp) then
         frac2 = ((pf - lowest) / range) * 100.0_dp
      end if
      pff = ieee_fma(0.5_dp, (frac2 - pff), pff)
      outReal(outIdx) = pff
      outIdx = outIdx + 1
      today = today + 1
   end do
   if (allocated(lineRing)) then
      if (allocated(lineRing)) deallocate (lineRing)
      if (allocated(lineRing)) deallocate (lineRing)
      allocate (lineRing(0:(30) - 1))
   end if
   if (allocated(lineSufHi)) then
      if (allocated(lineSufHi)) deallocate (lineSufHi)
      if (allocated(lineSufHi)) deallocate (lineSufHi)
      allocate (lineSufHi(0:(30) - 1))
   end if
   if (allocated(lineSufLo)) then
      if (allocated(lineSufLo)) deallocate (lineSufLo)
      if (allocated(lineSufLo)) deallocate (lineSufLo)
      allocate (lineSufLo(0:(30) - 1))
   end if
   if (allocated(pfRing)) then
      if (allocated(pfRing)) deallocate (pfRing)
      if (allocated(pfRing)) deallocate (pfRing)
      allocate (pfRing(0:(30) - 1))
   end if
   if (allocated(pfSufHi)) then
      if (allocated(pfSufHi)) deallocate (pfSufHi)
      if (allocated(pfSufHi)) deallocate (pfSufHi)
      allocate (pfSufHi(0:(30) - 1))
   end if
   if (allocated(pfSufLo)) then
      if (allocated(pfSufLo)) deallocate (pfSufLo)
      if (allocated(pfSufLo)) deallocate (pfSufLo)
      allocate (pfSufLo(0:(30) - 1))
   end if
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_STC

end module ta_func_stc
