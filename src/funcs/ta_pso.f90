!> Premier Stochastic Oscillator (Momentum Indicators): TA-Lib's TA_PSO,
!> translated from its C source (src/ta_func/ta_PSO.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_pso
use ta_common
use ta_defs
use ta_func_ema
implicit none
private
public :: TA_PSO_Lookback, TA_PSO

contains

integer function TA_PSO_Lookback(optInFastK_Period, optInEMAPeriod) result(ta_ret)
   integer, value :: optInFastK_Period
   integer, value :: optInEMAPeriod
   ta_ret = 0
   if (optInFastK_Period == TA_INTEGER_DEFAULT) then
      optInFastK_Period = 8
   else if ((optInFastK_Period < 1) .or. (optInFastK_Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInEMAPeriod == TA_INTEGER_DEFAULT) then
      optInEMAPeriod = 5
   else if ((optInEMAPeriod < 1) .or. (optInEMAPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = ((optInFastK_Period - 1) + TA_EMA_Lookback(optInEMAPeriod)) + TA_EMA_Lookback(optInEMAPeriod)
   return
end function TA_PSO_Lookback

integer function TA_PSO(startIdx, endIdx, inHigh, inLow, inClose, optInFastK_Period, optInEMAPeriod, outBegIdx, outNBElement,  &
   outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInFastK_Period
   integer, value :: optInEMAPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: local_sufHighest(0:30 - 1)
   real(dp), allocatable :: sufHighest(:)
   real(dp) :: local_preHighest(0:30 - 1)
   real(dp), allocatable :: preHighest(:)
   real(dp) :: local_sufLowest(0:30 - 1)
   real(dp), allocatable :: sufLowest(:)
   real(dp) :: local_preLowest(0:30 - 1)
   real(dp), allocatable :: preLowest(:)
   real(dp) :: emaK
   real(dp) :: emaBeta
   real(dp) :: highest
   real(dp) :: lowest
   real(dp) :: tmp
   real(dp) :: tempReal
   real(dp) :: fastK
   real(dp) :: nsk
   real(dp) :: ema1
   real(dp) :: ema2
   real(dp) :: sum1
   real(dp) :: sum2
   integer :: lookbackTotal
   integer :: lookbackEMA
   integer :: warmBars
   integer :: today
   integer :: i
   integer :: m
   integer :: blockStart
   integer :: blockNext
   integer :: nAvail
   integer :: outIdx
   integer :: nBar
   integer :: n2
   integer :: nOut
   ta_ret = 0
   if (allocated(sufHighest)) deallocate (sufHighest)
   allocate (sufHighest(0:(30) - 1))
   if (allocated(preHighest)) deallocate (preHighest)
   allocate (preHighest(0:(30) - 1))
   if (allocated(sufLowest)) deallocate (sufLowest)
   allocate (sufLowest(0:(30) - 1))
   if (allocated(preLowest)) deallocate (preLowest)
   allocate (preLowest(0:(30) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInFastK_Period == TA_INTEGER_DEFAULT) then
      optInFastK_Period = 8
   else if ((optInFastK_Period < 1) .or. (optInFastK_Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInEMAPeriod == TA_INTEGER_DEFAULT) then
      optInEMAPeriod = 5
   else if ((optInEMAPeriod < 1) .or. (optInEMAPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_PSO_Lookback(optInFastK_Period, optInEMAPeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   emaBeta = real((optInEMAPeriod - 1), dp) / real((optInEMAPeriod + 1), dp)
   emaK = 1.0_dp - emaBeta
   if (emaBeta < 0.5_dp) then
      emaBeta = 1.0_dp - emaK
   end if
   lookbackEMA = TA_EMA_Lookback(optInEMAPeriod)
   warmBars = lookbackEMA + lookbackEMA
   ema1 = 0.0_dp
   ema2 = 0.0_dp
   sum1 = 0.0_dp
   sum2 = 0.0_dp
   nBar = 0
   today = startIdx - warmBars
   blockStart = today - (optInFastK_Period - 1)
   outIdx = 0
   if (optInFastK_Period < 1) then
      ta_ret = TA_INTERNAL_ERROR + 491
      return
   end if
   if (optInFastK_Period > ((30))) then
      if (allocated(sufHighest)) deallocate (sufHighest)
      allocate (sufHighest(0:optInFastK_Period - 1))
      if (.not. allocated(sufHighest)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(sufHighest)) deallocate (sufHighest)
      allocate (sufHighest(0:(30) - 1))
   end if
   if (optInFastK_Period < 1) then
      ta_ret = TA_INTERNAL_ERROR + 492
      return
   end if
   if (optInFastK_Period > ((30))) then
      if (allocated(preHighest)) deallocate (preHighest)
      allocate (preHighest(0:optInFastK_Period - 1))
      if (.not. allocated(preHighest)) then
         if (allocated(sufHighest)) then
            if (allocated(sufHighest)) deallocate (sufHighest)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(preHighest)) deallocate (preHighest)
      allocate (preHighest(0:(30) - 1))
   end if
   if (optInFastK_Period < 1) then
      ta_ret = TA_INTERNAL_ERROR + 493
      return
   end if
   if (optInFastK_Period > ((30))) then
      if (allocated(sufLowest)) deallocate (sufLowest)
      allocate (sufLowest(0:optInFastK_Period - 1))
      if (.not. allocated(sufLowest)) then
         if (allocated(sufHighest)) then
            if (allocated(sufHighest)) deallocate (sufHighest)
         end if
         if (allocated(preHighest)) then
            if (allocated(preHighest)) deallocate (preHighest)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(sufLowest)) deallocate (sufLowest)
      allocate (sufLowest(0:(30) - 1))
   end if
   if (optInFastK_Period < 1) then
      ta_ret = TA_INTERNAL_ERROR + 494
      return
   end if
   if (optInFastK_Period > ((30))) then
      if (allocated(preLowest)) deallocate (preLowest)
      allocate (preLowest(0:optInFastK_Period - 1))
      if (.not. allocated(preLowest)) then
         if (allocated(sufHighest)) then
            if (allocated(sufHighest)) deallocate (sufHighest)
         end if
         if (allocated(preHighest)) then
            if (allocated(preHighest)) deallocate (preHighest)
         end if
         if (allocated(sufLowest)) then
            if (allocated(sufLowest)) deallocate (sufLowest)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(preLowest)) deallocate (preLowest)
      allocate (preLowest(0:(30) - 1))
   end if
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      today = optInFastK_Period - 1
      do while (today < startIdx)
         i = today - (optInFastK_Period - 1)
         highest = inHigh(i)
         lowest = inLow(i)
         do while (i < today)
            i = i + 1
            tmp = inHigh(i)
            if (tmp > highest) then
               highest = tmp
            end if
            tmp = inLow(i)
            if (tmp < lowest) then
               lowest = tmp
            end if
         end do
         tempReal = highest - lowest
         if (.not. (abs(tempReal) <= (0.00000000000001_dp * (abs(highest) + abs(lowest))))) then
            fastK = ((inClose(today) - lowest) / tempReal) * 100.0_dp
         else
            fastK = 50.0_dp
         end if
         nsk = 0.1_dp * (fastK - 50.0_dp)
         if (today == (optInFastK_Period - 1)) then
            ema1 = nsk
         else
            ema1 = ieee_fma(emaBeta, ema1, (emaK * nsk))
         end if
         if (today >= (startIdx - lookbackEMA)) then
            if (today == (startIdx - lookbackEMA)) then
               ema2 = ema1
            else
               ema2 = ieee_fma(emaBeta, ema2, (emaK * ema1))
            end if
         end if
         today = today + 1
      end do
      blockStart = today - (optInFastK_Period - 1)
      nBar = warmBars + 1
   end if
   do while (today <= endIdx)
      i = today
      highest = inHigh(i)
      lowest = inLow(i)
      sufHighest((optInFastK_Period - 1)) = highest
      sufLowest((optInFastK_Period - 1)) = lowest
      do while (i > blockStart)
         i = i - 1
         tmp = inHigh(i)
         if (tmp > highest) then
            highest = tmp
         end if
         tmp = inLow(i)
         if (tmp < lowest) then
            lowest = tmp
         end if
         sufHighest((i - blockStart)) = highest
         sufLowest((i - blockStart)) = lowest
      end do
      blockNext = blockStart + optInFastK_Period
      nAvail = (endIdx + 1) - blockNext
      if (nAvail > (optInFastK_Period - 1)) then
         nAvail = optInFastK_Period - 1
      end if
      preHighest(0) = sufHighest(0)
      preLowest(0) = sufLowest(0)
      if (nAvail > 0) then
         i = 1
         highest = inHigh(blockNext)
         lowest = inLow(blockNext)
         preHighest(1) = highest
         preLowest(1) = lowest
         do while (i < nAvail)
            tmp = inHigh((blockNext + i))
            if (tmp > highest) then
               highest = tmp
            end if
            tmp = inLow((blockNext + i))
            if (tmp < lowest) then
               lowest = tmp
            end if
            preHighest((i + 1)) = highest
            preLowest((i + 1)) = lowest
            i = i + 1
         end do
      end if
      nOut = 0
      m = 0
      do while (m <= nAvail)
         highest = sufHighest(m)
         if (preHighest(m) > highest) then
            highest = preHighest(m)
         end if
         lowest = sufLowest(m)
         if (preLowest(m) < lowest) then
            lowest = preLowest(m)
         end if
         tempReal = highest - lowest
         if (.not. (abs(tempReal) <= (0.00000000000001_dp * (abs(highest) + abs(lowest))))) then
            fastK = ((inClose((today + m)) - lowest) / tempReal) * 100.0_dp
         else
            fastK = 50.0_dp
         end if
         nsk = 0.1_dp * (fastK - 50.0_dp)
         if (nBar > warmBars) then
            ema1 = ieee_fma(emaBeta, ema1, (emaK * nsk))
            ema2 = ieee_fma(emaBeta, ema2, (emaK * ema1))
            outReal((outIdx + nOut)) = 0.5_dp * ema2
            nOut = nOut + 1
         else
            if (nBar < optInEMAPeriod) then
               sum1 = sum1 + nsk
               if (nBar == (optInEMAPeriod - 1)) then
                  ema1 = sum1 / optInEMAPeriod
               end if
            else
               ema1 = ieee_fma(emaBeta, ema1, (emaK * nsk))
            end if
            if (nBar >= lookbackEMA) then
               n2 = nBar - lookbackEMA
               if (n2 < optInEMAPeriod) then
                  sum2 = sum2 + ema1
                  if (n2 == (optInEMAPeriod - 1)) then
                     ema2 = sum2 / optInEMAPeriod
                  end if
               else
                  ema2 = ieee_fma(emaBeta, ema2, (emaK * ema1))
               end if
            end if
            if (nBar == warmBars) then
               outReal((outIdx + nOut)) = 0.5_dp * ema2
               nOut = nOut + 1
            end if
         end if
         nBar = nBar + 1
         m = m + 1
      end do
      i = 0
      do while (i < nOut)
         outReal(outIdx) = tanh(outReal(outIdx))
         outIdx = outIdx + 1
         i = i + 1
      end do
      today = (today + nAvail) + 1
      blockStart = blockNext
   end do
   if (allocated(sufHighest)) then
      if (allocated(sufHighest)) deallocate (sufHighest)
      if (allocated(sufHighest)) deallocate (sufHighest)
      allocate (sufHighest(0:(30) - 1))
   end if
   if (allocated(preHighest)) then
      if (allocated(preHighest)) deallocate (preHighest)
      if (allocated(preHighest)) deallocate (preHighest)
      allocate (preHighest(0:(30) - 1))
   end if
   if (allocated(sufLowest)) then
      if (allocated(sufLowest)) deallocate (sufLowest)
      if (allocated(sufLowest)) deallocate (sufLowest)
      allocate (sufLowest(0:(30) - 1))
   end if
   if (allocated(preLowest)) then
      if (allocated(preLowest)) deallocate (preLowest)
      if (allocated(preLowest)) deallocate (preLowest)
      allocate (preLowest(0:(30) - 1))
   end if
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_PSO

end module ta_func_pso
