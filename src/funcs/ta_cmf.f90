!> Chaikin Money Flow (Volume Indicators): TA-Lib's TA_CMF,
!> translated from its C source (src/ta_func/ta_CMF.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cmf
use ta_common
use ta_defs
implicit none
private
public :: TA_CMF_Lookback, TA_CMF

contains

integer function TA_CMF_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_CMF_Lookback

integer function TA_CMF(startIdx, endIdx, inHigh, inLow, inClose, inVolume, optInTimePeriod, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   real(dp), intent(in) :: inVolume(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: sumMFV
   real(dp) :: sumVol
   real(dp) :: high
   real(dp) :: low
   real(dp) :: close
   real(dp) :: tmp
   real(dp) :: mfv
   integer :: lookbackTotal
   integer :: outIdx
   integer :: i
   integer :: today
   integer :: nullRun
   integer :: liveVol
   real(dp) :: local_mfv_flow(0:50 - 1)
   real(dp), allocatable :: mfv_flow(:)
   real(dp) :: local_mfv_volume(0:50 - 1)
   real(dp), allocatable :: mfv_volume(:)
   integer :: mfv_Idx
   integer :: maxIdx_mfv
   ta_ret = 0
   if (allocated(mfv_flow)) deallocate (mfv_flow)
   allocate (mfv_flow(0:(50) - 1))
   if (allocated(mfv_volume)) deallocate (mfv_volume)
   allocate (mfv_volume(0:(50) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = optInTimePeriod - 1
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 314
      return
   end if
   if (optInTimePeriod > ((50))) then
      if (allocated(mfv_flow)) deallocate (mfv_flow)
      allocate (mfv_flow(0:optInTimePeriod - 1))
      if (.not. allocated(mfv_flow)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
      if (allocated(mfv_volume)) deallocate (mfv_volume)
      allocate (mfv_volume(0:optInTimePeriod - 1))
      if (.not. allocated(mfv_volume)) then
         if (allocated(mfv_flow)) deallocate (mfv_flow)
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(mfv_flow)) deallocate (mfv_flow)
      allocate (mfv_flow(0:(50) - 1))
      if (allocated(mfv_volume)) deallocate (mfv_volume)
      allocate (mfv_volume(0:(50) - 1))
   end if
   maxIdx_mfv = optInTimePeriod - 1
   mfv_Idx = 0
   outIdx = 0
   today = startIdx - lookbackTotal
   sumMFV = 0.0_dp
   sumVol = 0.0_dp
   nullRun = 0
   do i = optInTimePeriod, 0 + 1, -1
      high = inHigh(today)
      low = inLow(today)
      close = inClose(today)
      tmp = high - low
      if (tmp > 0.0_dp) then
         mfv = (((close - low) - (high - close)) / tmp) * inVolume(today)
      else
         mfv = 0.0_dp
      end if
      mfv_flow(mfv_Idx) = mfv
      mfv_volume(mfv_Idx) = inVolume(today)
      sumMFV = sumMFV + mfv
      sumVol = sumVol + inVolume(today)
      liveVol = merge(0, 1, (abs(inVolume(today)) <= 0.0_dp))
      nullRun = iand((nullRun + 1), (liveVol - 1))
      today = today + 1
      mfv_Idx = mfv_Idx + 1
      if (mfv_Idx > maxIdx_mfv) then
         mfv_Idx = 0
      end if
   end do
   if (sumVol > 0.0_dp) then
      outReal(outIdx) = sumMFV / sumVol
      outIdx = outIdx + 1
   else
      outReal(outIdx) = 0.0_dp
      outIdx = outIdx + 1
   end if
   do while (today <= endIdx)
      sumMFV = sumMFV - mfv_flow(mfv_Idx)
      sumVol = sumVol - mfv_volume(mfv_Idx)
      high = inHigh(today)
      low = inLow(today)
      close = inClose(today)
      tmp = high - low
      if (tmp > 0.0_dp) then
         mfv = (((close - low) - (high - close)) / tmp) * inVolume(today)
      else
         mfv = 0.0_dp
      end if
      mfv_flow(mfv_Idx) = mfv
      mfv_volume(mfv_Idx) = inVolume(today)
      sumMFV = sumMFV + mfv
      sumVol = sumVol + inVolume(today)
      liveVol = merge(0, 1, (abs(inVolume(today)) <= 0.0_dp))
      nullRun = iand((nullRun + 1), (liveVol - 1))
      today = today + 1
      if (.not. (.not. (nullRun >= optInTimePeriod))) then
         nullRun = optInTimePeriod
         sumMFV = 0.0_dp
         sumVol = 0.0_dp
         outReal(outIdx) = 0.0_dp
         outIdx = outIdx + 1
      else if (sumVol > 0.0_dp) then
         outReal(outIdx) = sumMFV / sumVol
         outIdx = outIdx + 1
      else
         outReal(outIdx) = 0.0_dp
         outIdx = outIdx + 1
      end if
      mfv_Idx = mfv_Idx + 1
      if (mfv_Idx > maxIdx_mfv) then
         mfv_Idx = 0
      end if
   end do
   if (allocated(mfv_flow)) then
      if (allocated(mfv_flow)) deallocate (mfv_flow)
      if (allocated(mfv_flow)) deallocate (mfv_flow)
      allocate (mfv_flow(0:(50) - 1))
   end if
   if (allocated(mfv_volume)) then
      if (allocated(mfv_volume)) deallocate (mfv_volume)
      if (allocated(mfv_volume)) deallocate (mfv_volume)
      allocate (mfv_volume(0:(50) - 1))
   end if
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CMF

end module ta_func_cmf
