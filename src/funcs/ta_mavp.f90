!> Moving average with variable period (Overlap Studies): TA-Lib's TA_MAVP,
!> translated from its C source (src/ta_func/ta_MAVP.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_mavp
use ta_common
use ta_defs
use ta_func_ma
implicit none
private
public :: TA_MAVP_WindowMode, TA_MAVP_Lookback, TA_MAVP

contains

integer function TA_MAVP_WindowMode(maType) result(ta_ret)
   integer, value :: maType
   ta_ret = 0
   select case (maType)
   case (TA_MAType_ALMA)
   case (TA_MAType_DISABLED)
      ta_ret = 1
      return
   case default
      ta_ret = 0
      return
   end select
end function TA_MAVP_WindowMode

integer function TA_MAVP_Lookback(optInMinPeriod, optInMaxPeriod, optInMAType) result(ta_ret)
   integer, value :: optInMinPeriod
   integer, value :: optInMaxPeriod
   integer, value :: optInMAType
   ta_ret = 0
   if (optInMinPeriod == TA_INTEGER_DEFAULT) then
      optInMinPeriod = 2
   else if ((optInMinPeriod < 1) .or. (optInMinPeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if (optInMaxPeriod == TA_INTEGER_DEFAULT) then
      optInMaxPeriod = 30
   else if ((optInMaxPeriod < 1) .or. (optInMaxPeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInMAType == TA_INTEGER_DEFAULT) .or. (optInMAType == TA_MAType_DEFAULT)) then
      optInMAType = 0
   else if ((optInMAType < 0) .or. (optInMAType > 16)) then
      ta_ret = -1
      return
   end if
   if (optInMinPeriod > optInMaxPeriod) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_MA_Lookback(optInMaxPeriod, optInMAType)
   return
end function TA_MAVP_Lookback

integer function TA_MAVP(startIdx, endIdx, inReal, inPeriods, optInMinPeriod, optInMaxPeriod, optInMAType, outBegIdx,  &
   outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   real(dp), intent(in) :: inPeriods(0:)
   integer, value :: optInMinPeriod
   integer, value :: optInMaxPeriod
   integer, value :: optInMAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: i
   integer :: lookbackTotal
   integer :: outputSize
   integer :: firstOut
   integer :: tempInt
   integer :: curPeriod
   real(dp) :: tempPeriod
   real(dp) :: minPeriodReal
   real(dp) :: maxPeriodReal
   integer :: firstOccurrence
   integer :: lastOccurrence
   integer :: bucketStart
   integer :: bucketEnd
   integer :: minUsed
   integer :: maxUsed
   integer, allocatable :: localPeriodArray(:)
   integer, allocatable :: sortedIdx(:)
   integer, allocatable :: bucketOfs(:)
   real(dp), allocatable :: localOutputArray(:)
   real(dp), allocatable :: localFinalArray(:)
   integer :: finalIsAllocated
   integer :: localBegIdx
   integer :: localNbElement
   integer :: retCode
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInMinPeriod == TA_INTEGER_DEFAULT) then
      optInMinPeriod = 2
   else if ((optInMinPeriod < 1) .or. (optInMinPeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInMaxPeriod == TA_INTEGER_DEFAULT) then
      optInMaxPeriod = 30
   else if ((optInMaxPeriod < 1) .or. (optInMaxPeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInMAType == TA_INTEGER_DEFAULT) .or. (optInMAType == TA_MAType_DEFAULT)) then
      optInMAType = 0
   else if ((optInMAType < 0) .or. (optInMAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInMinPeriod > optInMaxPeriod) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_MA_Lookback(optInMaxPeriod, optInMAType)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (lookbackTotal > startIdx) then
      firstOut = lookbackTotal
   else
      firstOut = startIdx
   end if
   if (firstOut > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outputSize = (endIdx - firstOut) + 1
   if (allocated(localPeriodArray)) deallocate (localPeriodArray)
   allocate (localPeriodArray(0:outputSize - 1))
   if (.not. allocated(localPeriodArray)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   finalIsAllocated = 0
   localFinalArray = outReal
   minUsed = optInMaxPeriod
   if (minUsed < 1) then
      minUsed = 1
   end if
   maxUsed = 1
   minPeriodReal = optInMinPeriod
   maxPeriodReal = optInMaxPeriod
   if (minPeriodReal < 1.0_dp) then
      minPeriodReal = 1.0_dp
   end if
   if (maxPeriodReal < 1.0_dp) then
      maxPeriodReal = 1.0_dp
   end if
   if (optInMinPeriod == optInMaxPeriod) then
      maxUsed = minUsed
   else
      do i = 0, outputSize - 1
         tempPeriod = inPeriods((startIdx + i))
         tempPeriod = merge(tempPeriod, minPeriodReal, (tempPeriod > minPeriodReal))
         tempPeriod = merge(tempPeriod, maxPeriodReal, (tempPeriod < maxPeriodReal))
         tempInt = int(tempPeriod)
         localPeriodArray(i) = tempInt
         minUsed = merge(tempInt, minUsed, (tempInt < minUsed))
         maxUsed = merge(tempInt, maxUsed, (tempInt > maxUsed))
      end do
   end if
   if ((maxUsed < minUsed) .or. ((maxUsed - minUsed) > 100000)) then
      if (allocated(localPeriodArray)) deallocate (localPeriodArray)
      if (finalIsAllocated /= 0) then
         if (allocated(localFinalArray)) deallocate (localFinalArray)
      end if
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (minUsed == maxUsed) then
      retCode = TA_MA(startIdx, endIdx, inReal, minUsed, optInMAType, localBegIdx, localNbElement, localFinalArray)
      if (retCode /= TA_SUCCESS) then
         if (allocated(localPeriodArray)) deallocate (localPeriodArray)
         if (finalIsAllocated /= 0) then
            if (allocated(localFinalArray)) deallocate (localFinalArray)
         end if
         outBegIdx = 0
         outNBElement = 0
         ta_ret = retCode
         return
      end if
   else
      if (allocated(localOutputArray)) deallocate (localOutputArray)
      allocate (localOutputArray(0:outputSize - 1))
      if (allocated(sortedIdx)) deallocate (sortedIdx)
      allocate (sortedIdx(0:outputSize - 1))
      if (allocated(bucketOfs)) deallocate (bucketOfs)
      allocate (bucketOfs(0:((maxUsed - minUsed) + 2) - 1))
      if (((.not. allocated(localOutputArray)) .or. (.not. allocated(sortedIdx))) .or. (.not. allocated(bucketOfs))) then
         if (allocated(localOutputArray)) deallocate (localOutputArray)
         if (allocated(sortedIdx)) deallocate (sortedIdx)
         if (allocated(bucketOfs)) deallocate (bucketOfs)
         if (allocated(localPeriodArray)) deallocate (localPeriodArray)
         if (finalIsAllocated /= 0) then
            if (allocated(localFinalArray)) deallocate (localFinalArray)
         end if
         outBegIdx = 0
         outNBElement = 0
         ta_ret = TA_ALLOC_ERR
         return
      end if
      do curPeriod = minUsed, (maxUsed + 1)
         bucketOfs((curPeriod - minUsed)) = 0
      end do
      do i = 0, outputSize - 1
         tempInt = localPeriodArray(i)
         bucketOfs(((tempInt + 1) - minUsed)) = bucketOfs(((tempInt + 1) - minUsed)) + 1
      end do
      do curPeriod = minUsed, maxUsed
         bucketOfs(((curPeriod + 1) - minUsed)) = bucketOfs(((curPeriod + 1) - minUsed)) + bucketOfs((curPeriod - minUsed))
      end do
      do i = 0, outputSize - 1
         tempInt = localPeriodArray(i)
         sortedIdx(bucketOfs((tempInt - minUsed))) = i
         bucketOfs((tempInt - minUsed)) = bucketOfs((tempInt - minUsed)) + 1
      end do
      bucketStart = 0
      do curPeriod = minUsed, maxUsed
         bucketEnd = bucketOfs((curPeriod - minUsed))
         if (bucketEnd > bucketStart) then
            firstOccurrence = sortedIdx(bucketStart)
            lastOccurrence = sortedIdx((bucketEnd - 1))
            retCode = TA_MA(startIdx, (startIdx + lastOccurrence), inReal, curPeriod, optInMAType, localBegIdx, localNbElement,  &
               localOutputArray)
            if (retCode /= TA_SUCCESS) then
               if (allocated(localOutputArray)) deallocate (localOutputArray)
               if (allocated(localPeriodArray)) deallocate (localPeriodArray)
               if (allocated(sortedIdx)) deallocate (sortedIdx)
               if (allocated(bucketOfs)) deallocate (bucketOfs)
               if (finalIsAllocated /= 0) then
                  if (allocated(localFinalArray)) deallocate (localFinalArray)
               end if
               outBegIdx = 0
               outNBElement = 0
               ta_ret = retCode
               return
            end if
            if ((lastOccurrence - firstOccurrence) == ((bucketEnd - 1) - bucketStart)) then
               localFinalArray(firstOccurrence:firstOccurrence + (bucketEnd - bucketStart) - 1) =  &
                  localOutputArray(firstOccurrence:firstOccurrence + (bucketEnd - bucketStart) - 1)
            else
               do i = bucketStart, bucketEnd - 1
                  tempInt = sortedIdx(i)
                  localFinalArray(tempInt) = localOutputArray(tempInt)
               end do
            end if
         end if
         bucketStart = bucketEnd
      end do
      if (allocated(localOutputArray)) deallocate (localOutputArray)
      if (allocated(sortedIdx)) deallocate (sortedIdx)
      if (allocated(bucketOfs)) deallocate (bucketOfs)
   end if
   if (.true.) then
      outReal(0:0 + outputSize - 1) = localFinalArray(0:0 + outputSize - 1)
   end if
   if (allocated(localPeriodArray)) deallocate (localPeriodArray)
   if (finalIsAllocated /= 0) then
      if (allocated(localFinalArray)) deallocate (localFinalArray)
   end if
   outBegIdx = startIdx
   outNBElement = outputSize
   ta_ret = TA_SUCCESS
   return
end function TA_MAVP

end module ta_func_mavp
