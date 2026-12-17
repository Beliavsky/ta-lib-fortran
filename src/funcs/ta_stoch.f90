!> Stochastic (Momentum Indicators): TA-Lib's TA_STOCH,
!> translated from its C source (src/ta_func/ta_STOCH.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_stoch
use ta_common
use ta_defs
use ta_func_ma
implicit none
private
public :: TA_STOCH_Lookback, TA_STOCH

contains

integer function TA_STOCH_Lookback(optInFastK_Period, optInSlowK_Period, optInSlowK_MAType, optInSlowD_Period, optInSlowD_MAType)  &
   result(ta_ret)
   integer, value :: optInFastK_Period
   integer, value :: optInSlowK_Period
   integer, value :: optInSlowK_MAType
   integer, value :: optInSlowD_Period
   integer, value :: optInSlowD_MAType
   integer :: retValue
   ta_ret = 0
   if (optInFastK_Period == TA_INTEGER_DEFAULT) then
      optInFastK_Period = 5
   else if ((optInFastK_Period < 1) .or. (optInFastK_Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSlowK_Period == TA_INTEGER_DEFAULT) then
      optInSlowK_Period = 3
   else if ((optInSlowK_Period < 1) .or. (optInSlowK_Period > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInSlowK_MAType == TA_INTEGER_DEFAULT) .or. (optInSlowK_MAType == TA_MAType_DEFAULT)) then
      optInSlowK_MAType = 0
   else if ((optInSlowK_MAType < 0) .or. (optInSlowK_MAType > 16)) then
      ta_ret = -1
      return
   end if
   if (optInSlowD_Period == TA_INTEGER_DEFAULT) then
      optInSlowD_Period = 3
   else if ((optInSlowD_Period < 1) .or. (optInSlowD_Period > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInSlowD_MAType == TA_INTEGER_DEFAULT) .or. (optInSlowD_MAType == TA_MAType_DEFAULT)) then
      optInSlowD_MAType = 0
   else if ((optInSlowD_MAType < 0) .or. (optInSlowD_MAType > 16)) then
      ta_ret = -1
      return
   end if
   retValue = optInFastK_Period - 1
   retValue = retValue + TA_MA_Lookback(optInSlowK_Period, optInSlowK_MAType)
   retValue = retValue + TA_MA_Lookback(optInSlowD_Period, optInSlowD_MAType)
   ta_ret = retValue
   return
end function TA_STOCH_Lookback

integer function TA_STOCH(startIdx, endIdx, inHigh, inLow, inClose, optInFastK_Period, optInSlowK_Period, optInSlowK_MAType,  &
   optInSlowD_Period, optInSlowD_MAType, outBegIdx, outNBElement, outSlowK, outSlowD) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInFastK_Period
   integer, value :: optInSlowK_Period
   integer, value :: optInSlowK_MAType
   integer, value :: optInSlowD_Period
   integer, value :: optInSlowD_MAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outSlowK(0:)
   real(dp), intent(inout) :: outSlowD(0:)
   real(dp) :: local_sufHighest(0:30 - 1)
   real(dp), allocatable :: sufHighest(:)
   real(dp) :: local_preHighest(0:30 - 1)
   real(dp), allocatable :: preHighest(:)
   real(dp) :: local_sufLowest(0:30 - 1)
   real(dp), allocatable :: sufLowest(:)
   real(dp) :: local_preLowest(0:30 - 1)
   real(dp), allocatable :: preLowest(:)
   integer :: retCode
   real(dp) :: lowest
   real(dp) :: highest
   real(dp) :: tmp
   real(dp), allocatable :: tempBuffer(:)
   integer :: outIdx
   integer :: lookbackTotal
   integer :: lookbackK
   integer :: lookbackKSlow
   integer :: lookbackDSlow
   integer :: trailingIdx
   integer :: today
   integer :: i
   integer :: slowKIdx
   integer :: bufferIsAllocated
   integer :: blockStart
   integer :: nAvail
   integer :: m
   integer :: blockNext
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
      optInFastK_Period = 5
   else if ((optInFastK_Period < 1) .or. (optInFastK_Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowK_Period == TA_INTEGER_DEFAULT) then
      optInSlowK_Period = 3
   else if ((optInSlowK_Period < 1) .or. (optInSlowK_Period > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInSlowK_MAType == TA_INTEGER_DEFAULT) .or. (optInSlowK_MAType == TA_MAType_DEFAULT)) then
      optInSlowK_MAType = 0
   else if ((optInSlowK_MAType < 0) .or. (optInSlowK_MAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSlowD_Period == TA_INTEGER_DEFAULT) then
      optInSlowD_Period = 3
   else if ((optInSlowD_Period < 1) .or. (optInSlowD_Period > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInSlowD_MAType == TA_INTEGER_DEFAULT) .or. (optInSlowD_MAType == TA_MAType_DEFAULT)) then
      optInSlowD_MAType = 0
   else if ((optInSlowD_MAType < 0) .or. (optInSlowD_MAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackK = optInFastK_Period - 1
   lookbackKSlow = TA_MA_Lookback(optInSlowK_Period, optInSlowK_MAType)
   lookbackDSlow = TA_MA_Lookback(optInSlowD_Period, optInSlowD_MAType)
   lookbackTotal = (lookbackK + lookbackDSlow) + lookbackKSlow
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      trailingIdx = 0
      slowKIdx = (startIdx - lookbackDSlow) - lookbackK
   else
      trailingIdx = startIdx - lookbackTotal
      slowKIdx = 0
   end if
   today = trailingIdx + lookbackK
   if (optInFastK_Period < 1) then
      ta_ret = TA_INTERNAL_ERROR + 567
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
      ta_ret = TA_INTERNAL_ERROR + 568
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
      ta_ret = TA_INTERNAL_ERROR + 569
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
      ta_ret = TA_INTERNAL_ERROR + 570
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
   bufferIsAllocated = 0
   bufferIsAllocated = 1
   if (allocated(tempBuffer)) deallocate (tempBuffer)
   allocate (tempBuffer(0:((endIdx - today) + 1) - 1))
   if (.not. allocated(tempBuffer)) then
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
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   blockStart = trailingIdx
   do while (today <= endIdx)
      i = (blockStart + optInFastK_Period) - 1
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
      highest = sufHighest(0)
      lowest = sufLowest(0)
      if (.not. (abs((highest - lowest)) <= (0.00000000000001_dp * (abs(highest) + abs(lowest))))) then
         tempBuffer(outIdx) = ((inClose(today) - lowest) / (highest - lowest)) * 100.0_dp
         outIdx = outIdx + 1
      else
         tempBuffer(outIdx) = 0.0_dp
         outIdx = outIdx + 1
      end if
      today = today + 1
      if (today <= endIdx) then
         blockNext = blockStart + optInFastK_Period
         nAvail = (endIdx - blockNext) + 1
         if (nAvail > (optInFastK_Period - 1)) then
            nAvail = optInFastK_Period - 1
         end if
         highest = inHigh(blockNext)
         lowest = inLow(blockNext)
         preHighest(0) = highest
         preLowest(0) = lowest
         i = 1
         do while (i < nAvail)
            tmp = inHigh((blockNext + i))
            if (tmp > highest) then
               highest = tmp
            end if
            tmp = inLow((blockNext + i))
            if (tmp < lowest) then
               lowest = tmp
            end if
            preHighest(i) = highest
            preLowest(i) = lowest
            i = i + 1
         end do
         m = 1
         do while (m <= nAvail)
            highest = sufHighest(m)
            if (preHighest((m - 1)) > highest) then
               highest = preHighest((m - 1))
            end if
            lowest = sufLowest(m)
            if (preLowest((m - 1)) < lowest) then
               lowest = preLowest((m - 1))
            end if
            if (.not. (abs((highest - lowest)) <= (0.00000000000001_dp * (abs(highest) + abs(lowest))))) then
               tempBuffer(outIdx) = ((inClose(((today + m) - 1)) - lowest) / (highest - lowest)) * 100.0_dp
               outIdx = outIdx + 1
            else
               tempBuffer(outIdx) = 0.0_dp
               outIdx = outIdx + 1
            end if
            m = m + 1
         end do
         today = today + nAvail
      end if
      blockStart = blockStart + optInFastK_Period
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
   retCode = TA_MA(slowKIdx, (outIdx - 1), (tempBuffer), optInSlowK_Period, optInSlowK_MAType, outBegIdx, outNBElement,  &
      tempBuffer)
   if ((retCode /= TA_SUCCESS) .or. (outNBElement == 0)) then
      if (bufferIsAllocated /= 0) then
         if (allocated(tempBuffer)) deallocate (tempBuffer)
      end if
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_MA(0, (outNBElement - 1), tempBuffer, optInSlowD_Period, optInSlowD_MAType, outBegIdx, outNBElement, outSlowD)
   if (retCode /= TA_SUCCESS) then
      if (bufferIsAllocated /= 0) then
         if (allocated(tempBuffer)) deallocate (tempBuffer)
      end if
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   outSlowK(0:0 + outNBElement - 1) = tempBuffer(lookbackDSlow:lookbackDSlow + outNBElement - 1)
   if (bufferIsAllocated /= 0) then
      if (allocated(tempBuffer)) deallocate (tempBuffer)
   end if
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_STOCH

end module ta_func_stoch
