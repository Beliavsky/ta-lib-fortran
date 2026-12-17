!> Money Flow Index (Momentum Indicators): TA-Lib's TA_MFI,
!> translated from its C source (src/ta_func/ta_MFI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_mfi
use ta_common
use ta_defs
implicit none
private
public :: TA_MFI_Lookback, TA_MFI

contains

integer function TA_MFI_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_MFI_Lookback

integer function TA_MFI(startIdx, endIdx, inHigh, inLow, inClose, inVolume, optInTimePeriod, outBegIdx, outNBElement, outReal)  &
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
   real(dp) :: posSumMF
   real(dp) :: negSumMF
   real(dp) :: prevValue
   real(dp) :: tempValue1
   real(dp) :: tempValue2
   real(dp) :: tempValue3
   real(dp) :: moneyFlow
   real(dp) :: posFlow
   real(dp) :: negFlow
   real(dp) :: posClamped
   integer :: lookbackTotal
   integer :: outIdx
   integer :: i
   integer :: today
   integer :: nullRun
   real(dp) :: local_mflow_positive(0:50 - 1)
   real(dp), allocatable :: mflow_positive(:)
   real(dp) :: local_mflow_negative(0:50 - 1)
   real(dp), allocatable :: mflow_negative(:)
   integer :: mflow_Idx
   integer :: maxIdx_mflow
   ta_ret = 0
   if (allocated(mflow_positive)) deallocate (mflow_positive)
   allocate (mflow_positive(0:(50) - 1))
   if (allocated(mflow_negative)) deallocate (mflow_negative)
   allocate (mflow_negative(0:(50) - 1))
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
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = optInTimePeriod
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 351
      return
   end if
   if (optInTimePeriod > ((50))) then
      if (allocated(mflow_positive)) deallocate (mflow_positive)
      allocate (mflow_positive(0:optInTimePeriod - 1))
      if (.not. allocated(mflow_positive)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
      if (allocated(mflow_negative)) deallocate (mflow_negative)
      allocate (mflow_negative(0:optInTimePeriod - 1))
      if (.not. allocated(mflow_negative)) then
         if (allocated(mflow_positive)) deallocate (mflow_positive)
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(mflow_positive)) deallocate (mflow_positive)
      allocate (mflow_positive(0:(50) - 1))
      if (allocated(mflow_negative)) deallocate (mflow_negative)
      allocate (mflow_negative(0:(50) - 1))
   end if
   maxIdx_mflow = optInTimePeriod - 1
   mflow_Idx = 0
   outIdx = 0
   today = startIdx - lookbackTotal
   prevValue = ((inHigh(today) + inLow(today)) + inClose(today)) / 3.0_dp
   posSumMF = 0.0_dp
   negSumMF = 0.0_dp
   nullRun = 0
   today = today + 1
   do i = optInTimePeriod, 0 + 1, -1
      tempValue1 = ((inHigh(today) + inLow(today)) + inClose(today)) / 3.0_dp
      tempValue2 = tempValue1 - prevValue
      tempValue3 = abs(tempValue1) + abs(prevValue)
      prevValue = tempValue1
      tempValue1 = tempValue1 * inVolume(today)
      today = today + 1
      moneyFlow = merge(0.0_dp, tempValue1, (abs(tempValue2) <= (0.00000000000001_dp * tempValue3)))
      posFlow = merge(0.0_dp, moneyFlow, (tempValue2 < 0.0_dp))
      negFlow = merge(moneyFlow, 0.0_dp, (tempValue2 < 0.0_dp))
      mflow_positive(mflow_Idx) = posFlow
      mflow_negative(mflow_Idx) = negFlow
      posSumMF = posSumMF + posFlow
      negSumMF = negSumMF + negFlow
      nullRun = merge((nullRun + 1), 0, (moneyFlow == 0.0_dp))
      if (.not. (.not. (nullRun >= optInTimePeriod))) then
         nullRun = optInTimePeriod
         posSumMF = 0.0_dp
         negSumMF = 0.0_dp
      end if
      mflow_Idx = mflow_Idx + 1
      if (mflow_Idx > maxIdx_mflow) then
         mflow_Idx = 0
      end if
   end do
   tempValue1 = posSumMF + negSumMF
   posClamped = merge(0.0_dp, merge(tempValue1, posSumMF, (posSumMF > tempValue1)), (posSumMF < 0.0_dp))
   if (tempValue1 <= 0.0_dp) then
      outReal(outIdx) = 0.0_dp
      outIdx = outIdx + 1
   else
      outReal(outIdx) = 100.0_dp * (posClamped / tempValue1)
      outIdx = outIdx + 1
   end if
   do while (today <= endIdx)
      posSumMF = posSumMF - mflow_positive(mflow_Idx)
      negSumMF = negSumMF - mflow_negative(mflow_Idx)
      tempValue1 = ((inHigh(today) + inLow(today)) + inClose(today)) / 3.0_dp
      tempValue2 = tempValue1 - prevValue
      tempValue3 = abs(tempValue1) + abs(prevValue)
      prevValue = tempValue1
      tempValue1 = tempValue1 * inVolume(today)
      today = today + 1
      moneyFlow = merge(0.0_dp, tempValue1, (abs(tempValue2) <= (0.00000000000001_dp * tempValue3)))
      posFlow = merge(0.0_dp, moneyFlow, (tempValue2 < 0.0_dp))
      negFlow = merge(moneyFlow, 0.0_dp, (tempValue2 < 0.0_dp))
      mflow_positive(mflow_Idx) = posFlow
      mflow_negative(mflow_Idx) = negFlow
      posSumMF = posSumMF + posFlow
      negSumMF = negSumMF + negFlow
      nullRun = merge((nullRun + 1), 0, (moneyFlow == 0.0_dp))
      if (.not. (.not. (nullRun >= optInTimePeriod))) then
         nullRun = optInTimePeriod
         posSumMF = 0.0_dp
         negSumMF = 0.0_dp
      end if
      tempValue1 = posSumMF + negSumMF
      posClamped = merge(0.0_dp, merge(tempValue1, posSumMF, (posSumMF > tempValue1)), (posSumMF < 0.0_dp))
      if (tempValue1 <= 0.0_dp) then
         outReal(outIdx) = 0.0_dp
         outIdx = outIdx + 1
      else
         outReal(outIdx) = 100.0_dp * (posClamped / tempValue1)
         outIdx = outIdx + 1
      end if
      mflow_Idx = mflow_Idx + 1
      if (mflow_Idx > maxIdx_mflow) then
         mflow_Idx = 0
      end if
   end do
   if (allocated(mflow_positive)) then
      if (allocated(mflow_positive)) deallocate (mflow_positive)
      if (allocated(mflow_positive)) deallocate (mflow_positive)
      allocate (mflow_positive(0:(50) - 1))
   end if
   if (allocated(mflow_negative)) then
      if (allocated(mflow_negative)) deallocate (mflow_negative)
      if (allocated(mflow_negative)) deallocate (mflow_negative)
      allocate (mflow_negative(0:(50) - 1))
   end if
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MFI

end module ta_func_mfi
