!> Rolling Maximum Drawdown (Volatility Indicators): TA-Lib's TA_MAXDD,
!> translated from its C source (src/ta_func/ta_MAXDD.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_maxdd
use ta_common
use ta_defs
implicit none
private
public :: TA_MAXDD_Lookback, TA_MAXDD

contains

integer function TA_MAXDD_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_MAXDD_Lookback

integer function TA_MAXDD(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: local_win(0:30 - 1)
   real(dp), allocatable :: win(:)
   real(dp) :: local_sufDrawdown(0:30 - 1)
   real(dp), allocatable :: sufDrawdown(:)
   real(dp) :: local_sufPeak(0:30 - 1)
   real(dp), allocatable :: sufPeak(:)
   real(dp) :: local_recPeak(0:30 - 1)
   real(dp), allocatable :: recPeak(:)
   real(dp) :: local_recLow(0:30 - 1)
   real(dp), allocatable :: recLow(:)
   real(dp) :: local_recDrawdown(0:30 - 1)
   real(dp), allocatable :: recDrawdown(:)
   integer :: lookback
   integer :: today
   integer :: outIdx
   integer :: i
   integer :: k
   integer :: blockStart
   integer :: haveFront
   integer :: frontLeft
   integer :: nRec
   integer :: nLow
   integer :: sp_2
   real(dp) :: peak
   real(dp) :: value
   real(dp) :: drawdown
   real(dp) :: maxDrawdown
   real(dp) :: trough
   real(dp) :: frontPeak
   real(dp) :: lowBefore
   real(dp) :: backLow
   real(dp) :: allDrawdown
   real(dp) :: newDrawdown
   logical :: ta_cond
   ta_ret = 0
   if (allocated(win)) deallocate (win)
   allocate (win(0:(30) - 1))
   if (allocated(sufDrawdown)) deallocate (sufDrawdown)
   allocate (sufDrawdown(0:(30) - 1))
   if (allocated(sufPeak)) deallocate (sufPeak)
   allocate (sufPeak(0:(30) - 1))
   if (allocated(recPeak)) deallocate (recPeak)
   allocate (recPeak(0:(30) - 1))
   if (allocated(recLow)) deallocate (recLow)
   allocate (recLow(0:(30) - 1))
   if (allocated(recDrawdown)) deallocate (recDrawdown)
   allocate (recDrawdown(0:(30) - 1))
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
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookback = optInTimePeriod - 1
   if (startIdx < lookback) then
      startIdx = lookback
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outBegIdx = startIdx
   outIdx = 0
   today = startIdx
   if (optInTimePeriod < 10) then
      do while (today <= endIdx)
         peak = 0.0_dp
         maxDrawdown = 0.0_dp
         i = optInTimePeriod
         do
            ta_cond = i /= 0
            i = i - 1
            if (.not. ta_cond) exit
            value = inReal((today - i))
            if ((i == (optInTimePeriod - 1)) .or. (value > peak)) then
               peak = value
            else if (peak /= 0.0_dp) then
               drawdown = (peak - value) / peak
               if (drawdown > maxDrawdown) then
                  maxDrawdown = drawdown
               end if
            end if
         end do
         outReal(outIdx) = 100.0_dp * maxDrawdown
         outIdx = outIdx + 1
         today = today + 1
      end do
      outNBElement = outIdx
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 559
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(win)) deallocate (win)
      allocate (win(0:optInTimePeriod - 1))
      if (.not. allocated(win)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(win)) deallocate (win)
      allocate (win(0:(30) - 1))
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 560
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(sufDrawdown)) deallocate (sufDrawdown)
      allocate (sufDrawdown(0:optInTimePeriod - 1))
      if (.not. allocated(sufDrawdown)) then
         if (allocated(win)) then
            if (allocated(win)) deallocate (win)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(sufDrawdown)) deallocate (sufDrawdown)
      allocate (sufDrawdown(0:(30) - 1))
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 561
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(sufPeak)) deallocate (sufPeak)
      allocate (sufPeak(0:optInTimePeriod - 1))
      if (.not. allocated(sufPeak)) then
         if (allocated(win)) then
            if (allocated(win)) deallocate (win)
         end if
         if (allocated(sufDrawdown)) then
            if (allocated(sufDrawdown)) deallocate (sufDrawdown)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(sufPeak)) deallocate (sufPeak)
      allocate (sufPeak(0:(30) - 1))
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 562
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(recPeak)) deallocate (recPeak)
      allocate (recPeak(0:optInTimePeriod - 1))
      if (.not. allocated(recPeak)) then
         if (allocated(win)) then
            if (allocated(win)) deallocate (win)
         end if
         if (allocated(sufDrawdown)) then
            if (allocated(sufDrawdown)) deallocate (sufDrawdown)
         end if
         if (allocated(sufPeak)) then
            if (allocated(sufPeak)) deallocate (sufPeak)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(recPeak)) deallocate (recPeak)
      allocate (recPeak(0:(30) - 1))
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 563
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(recLow)) deallocate (recLow)
      allocate (recLow(0:optInTimePeriod - 1))
      if (.not. allocated(recLow)) then
         if (allocated(win)) then
            if (allocated(win)) deallocate (win)
         end if
         if (allocated(sufDrawdown)) then
            if (allocated(sufDrawdown)) deallocate (sufDrawdown)
         end if
         if (allocated(sufPeak)) then
            if (allocated(sufPeak)) deallocate (sufPeak)
         end if
         if (allocated(recPeak)) then
            if (allocated(recPeak)) deallocate (recPeak)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(recLow)) deallocate (recLow)
      allocate (recLow(0:(30) - 1))
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 564
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(recDrawdown)) deallocate (recDrawdown)
      allocate (recDrawdown(0:optInTimePeriod - 1))
      if (.not. allocated(recDrawdown)) then
         if (allocated(win)) then
            if (allocated(win)) deallocate (win)
         end if
         if (allocated(sufDrawdown)) then
            if (allocated(sufDrawdown)) deallocate (sufDrawdown)
         end if
         if (allocated(sufPeak)) then
            if (allocated(sufPeak)) deallocate (sufPeak)
         end if
         if (allocated(recPeak)) then
            if (allocated(recPeak)) deallocate (recPeak)
         end if
         if (allocated(recLow)) then
            if (allocated(recLow)) deallocate (recLow)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(recDrawdown)) deallocate (recDrawdown)
      allocate (recDrawdown(0:(30) - 1))
   end if
   blockStart = startIdx - lookback
   haveFront = 0
   do while (blockStart <= endIdx)
      frontPeak = 0.0_dp
      if (haveFront /= 0) then
         sp_2 = 0
         peak = win(lookback)
         do i = lookback, 0, -1
            value = win(i)
            trough = value
            do while ((sp_2 > 0) .and. (recPeak((sp_2 - 1)) <= value))
               if (recLow((sp_2 - 1)) < trough) then
                  trough = recLow((sp_2 - 1))
               end if
               sp_2 = sp_2 - 1
            end do
            drawdown = 0.0_dp
            if (value > 0.0_dp) then
               drawdown = (value - trough) / value
            end if
            if ((sp_2 > 0) .and. (recDrawdown((sp_2 - 1)) > drawdown)) then
               drawdown = recDrawdown((sp_2 - 1))
            end if
            recPeak(sp_2) = value
            recLow(sp_2) = trough
            recDrawdown(sp_2) = drawdown
            sp_2 = sp_2 + 1
            sufDrawdown(i) = drawdown
            if (value > peak) then
               peak = value
            end if
            sufPeak(i) = peak
         end do
      end if
      nRec = 0
      nLow = 0
      trough = 0.0_dp
      backLow = 0.0_dp
      allDrawdown = 0.0_dp
      newDrawdown = 0.0_dp
      k = 0
      do while ((k < optInTimePeriod) .and. ((blockStart + k) <= endIdx))
         value = inReal((blockStart + k))
         win(k) = value
         frontLeft = 0
         if ((haveFront /= 0) .and. (k /= lookback)) then
            frontLeft = 1
            frontPeak = sufPeak((k + 1))
            do while ((nLow > 0) .and. (recPeak((nLow - 1)) > frontPeak))
               nLow = nLow - 1
               if ((nLow < (nRec - 1)) .and. (recDrawdown(nLow) > newDrawdown)) then
                  newDrawdown = recDrawdown(nLow)
               end if
            end do
         end if
         if ((nRec == 0) .or. (value > recPeak((nRec - 1)))) then
            if (nRec > 0) then
               peak = recPeak((nRec - 1))
               drawdown = 0.0_dp
               if (peak > 0.0_dp) then
                  drawdown = (peak - trough) / peak
               end if
               recDrawdown((nRec - 1)) = drawdown
               if (drawdown > allDrawdown) then
                  allDrawdown = drawdown
               end if
               if (((nRec - 1) >= nLow) .and. (drawdown > newDrawdown)) then
                  newDrawdown = drawdown
               end if
            end if
            recPeak(nRec) = value
            recLow(nRec) = backLow
            nRec = nRec + 1
            trough = value
            if ((frontLeft /= 0) .and. (value <= frontPeak)) then
               nLow = nLow + 1
            end if
         else if (value < trough) then
            trough = value
         end if
         if ((k == 0) .or. (value < backLow)) then
            backLow = value
         end if
         if ((blockStart + k) >= startIdx) then
            peak = recPeak((nRec - 1))
            drawdown = 0.0_dp
            if (peak > 0.0_dp) then
               drawdown = (peak - trough) / peak
            end if
            if (frontLeft == 0) then
               maxDrawdown = allDrawdown
               if (drawdown > maxDrawdown) then
                  maxDrawdown = drawdown
               end if
            else
               maxDrawdown = sufDrawdown((k + 1))
               if ((nLow > 0) .and. (frontPeak > 0.0_dp)) then
                  lowBefore = backLow
                  if (nLow < nRec) then
                     lowBefore = recLow(nLow)
                  end if
                  value = (frontPeak - lowBefore) / frontPeak
                  if (value > maxDrawdown) then
                     maxDrawdown = value
                  end if
               end if
               if (newDrawdown > maxDrawdown) then
                  maxDrawdown = newDrawdown
               end if
               if ((nLow < nRec) .and. (drawdown > maxDrawdown)) then
                  maxDrawdown = drawdown
               end if
            end if
            outReal(outIdx) = 100.0_dp * maxDrawdown
            outIdx = outIdx + 1
         end if
         k = k + 1
      end do
      haveFront = 1
      blockStart = blockStart + optInTimePeriod
   end do
   if (allocated(win)) then
      if (allocated(win)) deallocate (win)
      if (allocated(win)) deallocate (win)
      allocate (win(0:(30) - 1))
   end if
   if (allocated(sufDrawdown)) then
      if (allocated(sufDrawdown)) deallocate (sufDrawdown)
      if (allocated(sufDrawdown)) deallocate (sufDrawdown)
      allocate (sufDrawdown(0:(30) - 1))
   end if
   if (allocated(sufPeak)) then
      if (allocated(sufPeak)) deallocate (sufPeak)
      if (allocated(sufPeak)) deallocate (sufPeak)
      allocate (sufPeak(0:(30) - 1))
   end if
   if (allocated(recPeak)) then
      if (allocated(recPeak)) deallocate (recPeak)
      if (allocated(recPeak)) deallocate (recPeak)
      allocate (recPeak(0:(30) - 1))
   end if
   if (allocated(recLow)) then
      if (allocated(recLow)) deallocate (recLow)
      if (allocated(recLow)) deallocate (recLow)
      allocate (recLow(0:(30) - 1))
   end if
   if (allocated(recDrawdown)) then
      if (allocated(recDrawdown)) deallocate (recDrawdown)
      if (allocated(recDrawdown)) deallocate (recDrawdown)
      allocate (recDrawdown(0:(30) - 1))
   end if
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MAXDD

end module ta_func_maxdd
