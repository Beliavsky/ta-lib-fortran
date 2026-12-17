!> Know Sure Thing (Pring) (Momentum Indicators): TA-Lib's TA_KST,
!> translated from its C source (src/ta_func/ta_KST.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_kst
use ta_common
use ta_defs
implicit none
private
public :: TA_KST_Lookback, TA_KST

contains

integer function TA_KST_Lookback(optInROC1Period, optInROC2Period, optInROC3Period, optInROC4Period, optInSMA1Period,  &
   optInSMA2Period, optInSMA3Period, optInSMA4Period, optInSignalPeriod) result(ta_ret)
   integer, value :: optInROC1Period
   integer, value :: optInROC2Period
   integer, value :: optInROC3Period
   integer, value :: optInROC4Period
   integer, value :: optInSMA1Period
   integer, value :: optInSMA2Period
   integer, value :: optInSMA3Period
   integer, value :: optInSMA4Period
   integer, value :: optInSignalPeriod
   integer :: legMax
   integer :: leg
   ta_ret = 0
   if (optInROC1Period == TA_INTEGER_DEFAULT) then
      optInROC1Period = 10
   else if ((optInROC1Period < 1) .or. (optInROC1Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInROC2Period == TA_INTEGER_DEFAULT) then
      optInROC2Period = 15
   else if ((optInROC2Period < 1) .or. (optInROC2Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInROC3Period == TA_INTEGER_DEFAULT) then
      optInROC3Period = 20
   else if ((optInROC3Period < 1) .or. (optInROC3Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInROC4Period == TA_INTEGER_DEFAULT) then
      optInROC4Period = 30
   else if ((optInROC4Period < 1) .or. (optInROC4Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSMA1Period == TA_INTEGER_DEFAULT) then
      optInSMA1Period = 10
   else if ((optInSMA1Period < 1) .or. (optInSMA1Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSMA2Period == TA_INTEGER_DEFAULT) then
      optInSMA2Period = 10
   else if ((optInSMA2Period < 1) .or. (optInSMA2Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSMA3Period == TA_INTEGER_DEFAULT) then
      optInSMA3Period = 10
   else if ((optInSMA3Period < 1) .or. (optInSMA3Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSMA4Period == TA_INTEGER_DEFAULT) then
      optInSMA4Period = 15
   else if ((optInSMA4Period < 1) .or. (optInSMA4Period > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 1) .or. (optInSignalPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   legMax = (optInROC1Period + optInSMA1Period) - 1
   leg = (optInROC2Period + optInSMA2Period) - 1
   if (leg > legMax) then
      legMax = leg
   end if
   leg = (optInROC3Period + optInSMA3Period) - 1
   if (leg > legMax) then
      legMax = leg
   end if
   leg = (optInROC4Period + optInSMA4Period) - 1
   if (leg > legMax) then
      legMax = leg
   end if
   ta_ret = (legMax + optInSignalPeriod) - 1
   return
end function TA_KST_Lookback

integer function TA_KST(startIdx, endIdx, inReal, optInROC1Period, optInROC2Period, optInROC3Period, optInROC4Period,  &
   optInSMA1Period, optInSMA2Period, optInSMA3Period, optInSMA4Period, optInSignalPeriod, outBegIdx, outNBElement, outKST,  &
   outKSTSignal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInROC1Period
   integer, value :: optInROC2Period
   integer, value :: optInROC3Period
   integer, value :: optInROC4Period
   integer, value :: optInSMA1Period
   integer, value :: optInSMA2Period
   integer, value :: optInSMA3Period
   integer, value :: optInSMA4Period
   integer, value :: optInSignalPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outKST(0:)
   real(dp), intent(inout) :: outKSTSignal(0:)
   integer :: outIdx
   integer :: inIdx
   integer :: lookbackTotal
   integer :: sigStart
   integer :: den1
   integer :: den2
   integer :: den3
   integer :: den4
   real(dp) :: prior
   real(dp) :: roc
   real(dp) :: kst
   real(dp) :: sig
   real(dp) :: total1
   real(dp) :: total2
   real(dp) :: total3
   real(dp) :: total4
   real(dp) :: sigTotal
   real(dp) :: rcma1
   real(dp) :: rcma2
   real(dp) :: rcma3
   real(dp) :: rcma4
   real(dp) :: local_ring1(0:30 - 1)
   real(dp), allocatable :: ring1(:)
   integer :: ring1_Idx
   integer :: maxIdx_ring1
   real(dp) :: local_ring2(0:30 - 1)
   real(dp), allocatable :: ring2(:)
   integer :: ring2_Idx
   integer :: maxIdx_ring2
   real(dp) :: local_ring3(0:30 - 1)
   real(dp), allocatable :: ring3(:)
   integer :: ring3_Idx
   integer :: maxIdx_ring3
   real(dp) :: local_ring4(0:30 - 1)
   real(dp), allocatable :: ring4(:)
   integer :: ring4_Idx
   integer :: maxIdx_ring4
   real(dp) :: local_sigRing(0:30 - 1)
   real(dp), allocatable :: sigRing(:)
   integer :: sigRing_Idx
   integer :: maxIdx_sigRing
   ta_ret = 0
   if (allocated(ring1)) deallocate (ring1)
   allocate (ring1(0:(30) - 1))
   if (allocated(ring2)) deallocate (ring2)
   allocate (ring2(0:(30) - 1))
   if (allocated(ring3)) deallocate (ring3)
   allocate (ring3(0:(30) - 1))
   if (allocated(ring4)) deallocate (ring4)
   allocate (ring4(0:(30) - 1))
   if (allocated(sigRing)) deallocate (sigRing)
   allocate (sigRing(0:(30) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInROC1Period == TA_INTEGER_DEFAULT) then
      optInROC1Period = 10
   else if ((optInROC1Period < 1) .or. (optInROC1Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInROC2Period == TA_INTEGER_DEFAULT) then
      optInROC2Period = 15
   else if ((optInROC2Period < 1) .or. (optInROC2Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInROC3Period == TA_INTEGER_DEFAULT) then
      optInROC3Period = 20
   else if ((optInROC3Period < 1) .or. (optInROC3Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInROC4Period == TA_INTEGER_DEFAULT) then
      optInROC4Period = 30
   else if ((optInROC4Period < 1) .or. (optInROC4Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSMA1Period == TA_INTEGER_DEFAULT) then
      optInSMA1Period = 10
   else if ((optInSMA1Period < 1) .or. (optInSMA1Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSMA2Period == TA_INTEGER_DEFAULT) then
      optInSMA2Period = 10
   else if ((optInSMA2Period < 1) .or. (optInSMA2Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSMA3Period == TA_INTEGER_DEFAULT) then
      optInSMA3Period = 10
   else if ((optInSMA3Period < 1) .or. (optInSMA3Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSMA4Period == TA_INTEGER_DEFAULT) then
      optInSMA4Period = 15
   else if ((optInSMA4Period < 1) .or. (optInSMA4Period > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSignalPeriod == TA_INTEGER_DEFAULT) then
      optInSignalPeriod = 9
   else if ((optInSignalPeriod < 1) .or. (optInSignalPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_KST_Lookback(optInROC1Period, optInROC2Period, optInROC3Period, optInROC4Period, optInSMA1Period,  &
      optInSMA2Period, optInSMA3Period, optInSMA4Period, optInSignalPeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInSMA1Period < 1) then
      ta_ret = TA_INTERNAL_ERROR + 442
      return
   end if
   if (optInSMA1Period > ((30))) then
      if (allocated(ring1)) deallocate (ring1)
      allocate (ring1(0:optInSMA1Period - 1))
      if (.not. allocated(ring1)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(ring1)) deallocate (ring1)
      allocate (ring1(0:(30) - 1))
   end if
   maxIdx_ring1 = optInSMA1Period - 1
   ring1_Idx = 0
   if (optInSMA2Period < 1) then
      ta_ret = TA_INTERNAL_ERROR + 443
      return
   end if
   if (optInSMA2Period > ((30))) then
      if (allocated(ring2)) deallocate (ring2)
      allocate (ring2(0:optInSMA2Period - 1))
      if (.not. allocated(ring2)) then
         if (allocated(ring1)) then
            if (allocated(ring1)) deallocate (ring1)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(ring2)) deallocate (ring2)
      allocate (ring2(0:(30) - 1))
   end if
   maxIdx_ring2 = optInSMA2Period - 1
   ring2_Idx = 0
   if (optInSMA3Period < 1) then
      ta_ret = TA_INTERNAL_ERROR + 444
      return
   end if
   if (optInSMA3Period > ((30))) then
      if (allocated(ring3)) deallocate (ring3)
      allocate (ring3(0:optInSMA3Period - 1))
      if (.not. allocated(ring3)) then
         if (allocated(ring1)) then
            if (allocated(ring1)) deallocate (ring1)
         end if
         if (allocated(ring2)) then
            if (allocated(ring2)) deallocate (ring2)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(ring3)) deallocate (ring3)
      allocate (ring3(0:(30) - 1))
   end if
   maxIdx_ring3 = optInSMA3Period - 1
   ring3_Idx = 0
   if (optInSMA4Period < 1) then
      ta_ret = TA_INTERNAL_ERROR + 445
      return
   end if
   if (optInSMA4Period > ((30))) then
      if (allocated(ring4)) deallocate (ring4)
      allocate (ring4(0:optInSMA4Period - 1))
      if (.not. allocated(ring4)) then
         if (allocated(ring1)) then
            if (allocated(ring1)) deallocate (ring1)
         end if
         if (allocated(ring2)) then
            if (allocated(ring2)) deallocate (ring2)
         end if
         if (allocated(ring3)) then
            if (allocated(ring3)) deallocate (ring3)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(ring4)) deallocate (ring4)
      allocate (ring4(0:(30) - 1))
   end if
   maxIdx_ring4 = optInSMA4Period - 1
   ring4_Idx = 0
   if (optInSignalPeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 446
      return
   end if
   if (optInSignalPeriod > ((30))) then
      if (allocated(sigRing)) deallocate (sigRing)
      allocate (sigRing(0:optInSignalPeriod - 1))
      if (.not. allocated(sigRing)) then
         if (allocated(ring1)) then
            if (allocated(ring1)) deallocate (ring1)
         end if
         if (allocated(ring2)) then
            if (allocated(ring2)) deallocate (ring2)
         end if
         if (allocated(ring3)) then
            if (allocated(ring3)) deallocate (ring3)
         end if
         if (allocated(ring4)) then
            if (allocated(ring4)) deallocate (ring4)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(sigRing)) deallocate (sigRing)
      allocate (sigRing(0:(30) - 1))
   end if
   maxIdx_sigRing = optInSignalPeriod - 1
   sigRing_Idx = 0
   sigStart = startIdx - (optInSignalPeriod - 1)
   sigTotal = 0.0_dp
   total4 = sigTotal
   total3 = total4
   total2 = total3
   total1 = total2
   inIdx = sigStart - (optInSMA1Period - 1)
   den1 = inIdx - optInROC1Period
   do while (inIdx < sigStart)
      prior = inReal(den1)
      den1 = den1 + 1
      roc = merge((((inReal(inIdx) / prior) - 1.0_dp) * 100.0_dp), 0.0_dp, (prior /= 0.0_dp))
      total1 = total1 + roc
      ring1(ring1_Idx) = roc
      ring1_Idx = ring1_Idx + 1
      if (ring1_Idx > maxIdx_ring1) then
         ring1_Idx = 0
      end if
      inIdx = inIdx + 1
   end do
   inIdx = sigStart - (optInSMA2Period - 1)
   den2 = inIdx - optInROC2Period
   do while (inIdx < sigStart)
      prior = inReal(den2)
      den2 = den2 + 1
      roc = merge((((inReal(inIdx) / prior) - 1.0_dp) * 100.0_dp), 0.0_dp, (prior /= 0.0_dp))
      total2 = total2 + roc
      ring2(ring2_Idx) = roc
      ring2_Idx = ring2_Idx + 1
      if (ring2_Idx > maxIdx_ring2) then
         ring2_Idx = 0
      end if
      inIdx = inIdx + 1
   end do
   inIdx = sigStart - (optInSMA3Period - 1)
   den3 = inIdx - optInROC3Period
   do while (inIdx < sigStart)
      prior = inReal(den3)
      den3 = den3 + 1
      roc = merge((((inReal(inIdx) / prior) - 1.0_dp) * 100.0_dp), 0.0_dp, (prior /= 0.0_dp))
      total3 = total3 + roc
      ring3(ring3_Idx) = roc
      ring3_Idx = ring3_Idx + 1
      if (ring3_Idx > maxIdx_ring3) then
         ring3_Idx = 0
      end if
      inIdx = inIdx + 1
   end do
   inIdx = sigStart - (optInSMA4Period - 1)
   den4 = inIdx - optInROC4Period
   do while (inIdx < sigStart)
      prior = inReal(den4)
      den4 = den4 + 1
      roc = merge((((inReal(inIdx) / prior) - 1.0_dp) * 100.0_dp), 0.0_dp, (prior /= 0.0_dp))
      total4 = total4 + roc
      ring4(ring4_Idx) = roc
      ring4_Idx = ring4_Idx + 1
      if (ring4_Idx > maxIdx_ring4) then
         ring4_Idx = 0
      end if
      inIdx = inIdx + 1
   end do
   inIdx = sigStart
   do while (inIdx < startIdx)
      prior = inReal(den1)
      den1 = den1 + 1
      roc = merge((((inReal(inIdx) / prior) - 1.0_dp) * 100.0_dp), 0.0_dp, (prior /= 0.0_dp))
      total1 = total1 + roc
      rcma1 = total1 / real(optInSMA1Period, dp)
      ring1(ring1_Idx) = roc
      ring1_Idx = ring1_Idx + 1
      if (ring1_Idx > maxIdx_ring1) then
         ring1_Idx = 0
      end if
      total1 = total1 - ring1(ring1_Idx)
      prior = inReal(den2)
      den2 = den2 + 1
      roc = merge((((inReal(inIdx) / prior) - 1.0_dp) * 100.0_dp), 0.0_dp, (prior /= 0.0_dp))
      total2 = total2 + roc
      rcma2 = total2 / real(optInSMA2Period, dp)
      ring2(ring2_Idx) = roc
      ring2_Idx = ring2_Idx + 1
      if (ring2_Idx > maxIdx_ring2) then
         ring2_Idx = 0
      end if
      total2 = total2 - ring2(ring2_Idx)
      prior = inReal(den3)
      den3 = den3 + 1
      roc = merge((((inReal(inIdx) / prior) - 1.0_dp) * 100.0_dp), 0.0_dp, (prior /= 0.0_dp))
      total3 = total3 + roc
      rcma3 = total3 / real(optInSMA3Period, dp)
      ring3(ring3_Idx) = roc
      ring3_Idx = ring3_Idx + 1
      if (ring3_Idx > maxIdx_ring3) then
         ring3_Idx = 0
      end if
      total3 = total3 - ring3(ring3_Idx)
      prior = inReal(den4)
      den4 = den4 + 1
      roc = merge((((inReal(inIdx) / prior) - 1.0_dp) * 100.0_dp), 0.0_dp, (prior /= 0.0_dp))
      total4 = total4 + roc
      rcma4 = total4 / real(optInSMA4Period, dp)
      ring4(ring4_Idx) = roc
      ring4_Idx = ring4_Idx + 1
      if (ring4_Idx > maxIdx_ring4) then
         ring4_Idx = 0
      end if
      total4 = total4 - ring4(ring4_Idx)
      kst = ieee_fma(4.0_dp, rcma4, ieee_fma(3.0_dp, rcma3, ieee_fma(2.0_dp, rcma2, rcma1)))
      sigTotal = sigTotal + kst
      sigRing(sigRing_Idx) = kst
      sigRing_Idx = sigRing_Idx + 1
      if (sigRing_Idx > maxIdx_sigRing) then
         sigRing_Idx = 0
      end if
      inIdx = inIdx + 1
   end do
   outIdx = 0
   do while (inIdx <= endIdx)
      prior = inReal(den1)
      den1 = den1 + 1
      roc = merge((((inReal(inIdx) / prior) - 1.0_dp) * 100.0_dp), 0.0_dp, (prior /= 0.0_dp))
      total1 = total1 + roc
      rcma1 = total1 / real(optInSMA1Period, dp)
      ring1(ring1_Idx) = roc
      ring1_Idx = ring1_Idx + 1
      if (ring1_Idx > maxIdx_ring1) then
         ring1_Idx = 0
      end if
      total1 = total1 - ring1(ring1_Idx)
      prior = inReal(den2)
      den2 = den2 + 1
      roc = merge((((inReal(inIdx) / prior) - 1.0_dp) * 100.0_dp), 0.0_dp, (prior /= 0.0_dp))
      total2 = total2 + roc
      rcma2 = total2 / real(optInSMA2Period, dp)
      ring2(ring2_Idx) = roc
      ring2_Idx = ring2_Idx + 1
      if (ring2_Idx > maxIdx_ring2) then
         ring2_Idx = 0
      end if
      total2 = total2 - ring2(ring2_Idx)
      prior = inReal(den3)
      den3 = den3 + 1
      roc = merge((((inReal(inIdx) / prior) - 1.0_dp) * 100.0_dp), 0.0_dp, (prior /= 0.0_dp))
      total3 = total3 + roc
      rcma3 = total3 / real(optInSMA3Period, dp)
      ring3(ring3_Idx) = roc
      ring3_Idx = ring3_Idx + 1
      if (ring3_Idx > maxIdx_ring3) then
         ring3_Idx = 0
      end if
      total3 = total3 - ring3(ring3_Idx)
      prior = inReal(den4)
      den4 = den4 + 1
      roc = merge((((inReal(inIdx) / prior) - 1.0_dp) * 100.0_dp), 0.0_dp, (prior /= 0.0_dp))
      total4 = total4 + roc
      rcma4 = total4 / real(optInSMA4Period, dp)
      ring4(ring4_Idx) = roc
      ring4_Idx = ring4_Idx + 1
      if (ring4_Idx > maxIdx_ring4) then
         ring4_Idx = 0
      end if
      total4 = total4 - ring4(ring4_Idx)
      kst = ieee_fma(4.0_dp, rcma4, ieee_fma(3.0_dp, rcma3, ieee_fma(2.0_dp, rcma2, rcma1)))
      sigTotal = sigTotal + kst
      sig = sigTotal / real(optInSignalPeriod, dp)
      sigRing(sigRing_Idx) = kst
      sigRing_Idx = sigRing_Idx + 1
      if (sigRing_Idx > maxIdx_sigRing) then
         sigRing_Idx = 0
      end if
      sigTotal = sigTotal - sigRing(sigRing_Idx)
      outKST(outIdx) = kst
      outKSTSignal(outIdx) = sig
      outIdx = outIdx + 1
      inIdx = inIdx + 1
   end do
   if (allocated(ring1)) then
      if (allocated(ring1)) deallocate (ring1)
      if (allocated(ring1)) deallocate (ring1)
      allocate (ring1(0:(30) - 1))
   end if
   if (allocated(ring2)) then
      if (allocated(ring2)) deallocate (ring2)
      if (allocated(ring2)) deallocate (ring2)
      allocate (ring2(0:(30) - 1))
   end if
   if (allocated(ring3)) then
      if (allocated(ring3)) deallocate (ring3)
      if (allocated(ring3)) deallocate (ring3)
      allocate (ring3(0:(30) - 1))
   end if
   if (allocated(ring4)) then
      if (allocated(ring4)) deallocate (ring4)
      if (allocated(ring4)) deallocate (ring4)
      allocate (ring4(0:(30) - 1))
   end if
   if (allocated(sigRing)) then
      if (allocated(sigRing)) deallocate (sigRing)
      if (allocated(sigRing)) deallocate (sigRing)
      allocate (sigRing(0:(30) - 1))
   end if
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_KST

end module ta_func_kst
