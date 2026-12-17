!> Fisher Transform (Momentum Indicators): TA-Lib's TA_FISHER,
!> translated from its C source (src/ta_func/ta_FISHER.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_fisher
use ta_common
use ta_defs
implicit none
private
public :: TA_FISHER_Lookback, TA_FISHER

contains

integer function TA_FISHER_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = (optInTimePeriod - 1) + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_FISHER), merge((((5 * (10 + 6)) + 1) / 2), (((5  &
      * (19 + 6)) + 1) / 2), (TA_Globals%unstablePeriod(TA_FUNC_UNST_FISHER) == (100000000 + 4))),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_FISHER) <= 100000000))
   return
end function TA_FISHER_Lookback

integer function TA_FISHER(startIdx, endIdx, inHigh, inLow, optInTimePeriod, outBegIdx, outNBElement, outFisher, outTrigger)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outFisher(0:)
   real(dp), intent(inout) :: outTrigger(0:)
   real(dp) :: local_sufHighest(0:30 - 1)
   real(dp), allocatable :: sufHighest(:)
   real(dp) :: local_preHighest(0:30 - 1)
   real(dp), allocatable :: preHighest(:)
   real(dp) :: local_sufLowest(0:30 - 1)
   real(dp), allocatable :: sufLowest(:)
   real(dp) :: local_preLowest(0:30 - 1)
   real(dp), allocatable :: preLowest(:)
   real(dp) :: price
   real(dp) :: highest
   real(dp) :: lowest
   real(dp) :: ratio
   real(dp) :: smoothed
   real(dp) :: fish
   real(dp) :: prevFish
   real(dp) :: tempReal
   real(dp) :: tempHigh
   real(dp) :: tempLow
   integer :: outIdx
   integer :: lookbackTotal
   integer :: unstablePeriod
   integer :: nbInitialElementNeeded
   integer :: today
   integer :: i
   integer :: m
   integer :: blockStart
   integer :: blockNext
   integer :: nAvail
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
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   nbInitialElementNeeded = TA_FISHER_Lookback(optInTimePeriod)
   if (startIdx < nbInitialElementNeeded) then
      startIdx = nbInitialElementNeeded
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   lookbackTotal = optInTimePeriod - 1
   unstablePeriod = nbInitialElementNeeded - lookbackTotal
   smoothed = 0.0_dp
   prevFish = 0.0_dp
   today = startIdx - unstablePeriod
   blockStart = today - lookbackTotal
   outIdx = 0
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 486
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(sufHighest)) deallocate (sufHighest)
      allocate (sufHighest(0:optInTimePeriod - 1))
      if (.not. allocated(sufHighest)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(sufHighest)) deallocate (sufHighest)
      allocate (sufHighest(0:(30) - 1))
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 487
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(preHighest)) deallocate (preHighest)
      allocate (preHighest(0:optInTimePeriod - 1))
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
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 488
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(sufLowest)) deallocate (sufLowest)
      allocate (sufLowest(0:optInTimePeriod - 1))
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
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 489
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(preLowest)) deallocate (preLowest)
      allocate (preLowest(0:optInTimePeriod - 1))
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
   do while (today <= endIdx)
      i = today
      tempHigh = inHigh(i)
      tempLow = inLow(i)
      highest = (tempHigh + tempLow) / 2.0_dp
      lowest = highest
      sufHighest((optInTimePeriod - 1)) = highest
      sufLowest((optInTimePeriod - 1)) = lowest
      do while (i > blockStart)
         i = i - 1
         tempHigh = inHigh(i)
         tempLow = inLow(i)
         tempReal = (tempHigh + tempLow) / 2.0_dp
         if (tempReal > highest) then
            highest = tempReal
         end if
         if (tempReal < lowest) then
            lowest = tempReal
         end if
         sufHighest((i - blockStart)) = highest
         sufLowest((i - blockStart)) = lowest
      end do
      blockNext = blockStart + optInTimePeriod
      nAvail = (endIdx + 1) - blockNext
      if (nAvail > (optInTimePeriod - 1)) then
         nAvail = optInTimePeriod - 1
      end if
      preHighest(0) = sufHighest(0)
      preLowest(0) = sufLowest(0)
      if (nAvail > 0) then
         tempHigh = inHigh(blockNext)
         tempLow = inLow(blockNext)
         highest = (tempHigh + tempLow) / 2.0_dp
         lowest = highest
         preHighest(1) = highest
         preLowest(1) = lowest
         i = 1
         do while (i < nAvail)
            tempHigh = inHigh((blockNext + i))
            tempLow = inLow((blockNext + i))
            tempReal = (tempHigh + tempLow) / 2.0_dp
            if (tempReal > highest) then
               highest = tempReal
            end if
            if (tempReal < lowest) then
               lowest = tempReal
            end if
            preHighest((i + 1)) = highest
            preLowest((i + 1)) = lowest
            i = i + 1
         end do
      end if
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
         tempHigh = inHigh((today + m))
         tempLow = inLow((today + m))
         price = (tempHigh + tempLow) / 2.0_dp
         tempReal = highest - lowest
         if (.not. (abs(tempReal) <= (0.00000000000001_dp * (abs(highest) + abs(lowest))))) then
            ratio = (price - lowest) / tempReal
         else
            ratio = 0.5_dp
         end if
         smoothed = ieee_fma(0.67_dp, smoothed, ((0.33_dp * 2.0_dp) * (ratio - 0.5_dp)))
         if (smoothed > 0.99_dp) then
            smoothed = 0.999_dp
         end if
         if (smoothed < (-0.99_dp)) then
            smoothed = -0.999_dp
         end if
         fish = ieee_fma(0.5_dp, log(((1.0_dp + smoothed) / (1.0_dp - smoothed))), (0.5_dp * prevFish))
         if ((today + m) >= startIdx) then
            outFisher(outIdx) = fish
            outTrigger(outIdx) = prevFish
            outIdx = outIdx + 1
         end if
         prevFish = fish
         m = m + 1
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
end function TA_FISHER

end module ta_func_fisher
