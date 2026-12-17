!> Arnaud Legoux Moving Average (Overlap Studies): TA-Lib's TA_ALMA,
!> translated from its C source (src/ta_func/ta_ALMA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_alma
use ta_common
use ta_defs
implicit none
private
public :: TA_ALMA_Lookback, TA_ALMA

contains

integer function TA_ALMA_Lookback(optInTimePeriod, optInSigma, optInOffset) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInSigma
   real(dp), value :: optInOffset
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 9
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInSigma == (-4e+37_dp)) then
      optInSigma = 6
   else if (.not. ((optInSigma >= 1e-2_dp) .and. (optInSigma <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInOffset == (-4e+37_dp)) then
      optInOffset = 0.85_dp
   else if (.not. ((optInOffset >= 0e0_dp) .and. (optInOffset <= 1e0_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_ALMA_Lookback

integer function TA_ALMA(startIdx, endIdx, inReal, optInTimePeriod, optInSigma, optInOffset, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInSigma
   real(dp), value :: optInOffset
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: sum_2
   real(dp) :: s
   real(dp) :: twoSSq
   real(dp) :: d
   real(dp) :: norm
   real(dp) :: wj
   real(dp) :: s0
   real(dp) :: s1
   real(dp) :: s2
   real(dp) :: s3
   integer :: lookbackTotal
   integer :: outIdx
   integer :: i
   integer :: j
   integer :: w
   integer :: m
   integer :: b
   real(dp) :: local_weights(0:30 - 1)
   real(dp), allocatable :: weights(:)
   ta_ret = 0
   if (allocated(weights)) deallocate (weights)
   allocate (weights(0:(30) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 9
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInSigma == (-4e+37_dp)) then
      optInSigma = 6
   else if (.not. ((optInSigma >= 1e-2_dp) .and. (optInSigma <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInOffset == (-4e+37_dp)) then
      optInOffset = 0.85_dp
   else if (.not. ((optInOffset >= 0e0_dp) .and. (optInOffset <= 1e0_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = optInTimePeriod - 1
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInTimePeriod == 1) then
      outBegIdx = startIdx
      outNBElement = (endIdx - startIdx) + 1
      i = startIdx
      do outIdx = 0, outNBElement - 1
         outReal(outIdx) = inReal(i)
         i = i + 1
      end do
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 459
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(weights)) deallocate (weights)
      allocate (weights(0:optInTimePeriod - 1))
      if (.not. allocated(weights)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(weights)) deallocate (weights)
      allocate (weights(0:(30) - 1))
   end if
   m = int(c_floor((optInOffset * real(lookbackTotal, dp))))
   s = real(optInTimePeriod, dp) / optInSigma
   twoSSq = (2.0_dp * s) * s
   norm = 0.0_dp
   do j = 0, optInTimePeriod - 1
      d = real((j - m), dp)
      weights(j) = exp(((-(d * d)) / twoSSq))
      norm = norm + weights(j)
   end do
   do j = 0, optInTimePeriod - 1
      weights(j) = weights(j) / norm
   end do
   outIdx = 0
   i = startIdx
   do while ((i + 3) <= endIdx)
      s0 = 0.0_dp
      s1 = 0.0_dp
      s2 = 0.0_dp
      s3 = 0.0_dp
      b = i - lookbackTotal
      do j = 0, optInTimePeriod - 1
         wj = weights(j)
         s0 = s0 + (wj * inReal(b))
         s1 = s1 + (wj * inReal((b + 1)))
         s2 = s2 + (wj * inReal((b + 2)))
         s3 = s3 + (wj * inReal((b + 3)))
         b = b + 1
      end do
      outReal(outIdx) = s0
      outReal((outIdx + 1)) = s1
      outReal((outIdx + 2)) = s2
      outReal((outIdx + 3)) = s3
      outIdx = outIdx + 4
      i = i + 4
   end do
   do while (i <= endIdx)
      sum_2 = 0.0_dp
      w = 0
      do j = (i - lookbackTotal), i
         sum_2 = sum_2 + (weights(w) * inReal(j))
         w = w + 1
      end do
      outReal(outIdx) = sum_2
      outIdx = outIdx + 1
      i = i + 1
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   if (allocated(weights)) then
      if (allocated(weights)) deallocate (weights)
      if (allocated(weights)) deallocate (weights)
      allocate (weights(0:(30) - 1))
   end if
   ta_ret = TA_SUCCESS
   return
end function TA_ALMA

end module ta_func_alma
