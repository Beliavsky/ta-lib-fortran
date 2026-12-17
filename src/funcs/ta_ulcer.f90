!> Ulcer Index (Volatility Indicators): TA-Lib's TA_ULCER,
!> translated from its C source (src/ta_func/ta_ULCER.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_ulcer
use ta_common
use ta_defs
implicit none
private
public :: TA_ULCER_Lookback, TA_ULCER

contains

integer function TA_ULCER_Lookback(optInTimePeriod) result(ta_ret)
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
end function TA_ULCER_Lookback

integer function TA_ULCER(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: peak
   real(dp) :: scale
   real(dp) :: value
   real(dp) :: drawdown
   real(dp) :: sumSq
   real(dp) :: p0
   real(dp) :: p1
   real(dp) :: p2
   real(dp) :: p3
   real(dp) :: c0
   real(dp) :: c1
   real(dp) :: c2
   real(dp) :: c3
   real(dp) :: s0
   real(dp) :: s1
   real(dp) :: s2
   real(dp) :: s3
   integer :: lookback
   integer :: today
   integer :: outIdx
   integer :: i
   integer :: j
   integer :: b
   logical :: ta_cond
   ta_ret = 0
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
   do while ((today + 3) <= endIdx)
      b = today - lookback
      p0 = inReal(b)
      p1 = inReal((b + 1))
      p2 = inReal((b + 2))
      p3 = inReal((b + 3))
      c0 = 0.0_dp
      if (p0 /= 0.0_dp) then
         c0 = 100.0_dp / p0
      end if
      c1 = 0.0_dp
      if (p1 /= 0.0_dp) then
         c1 = 100.0_dp / p1
      end if
      c2 = 0.0_dp
      if (p2 /= 0.0_dp) then
         c2 = 100.0_dp / p2
      end if
      c3 = 0.0_dp
      if (p3 /= 0.0_dp) then
         c3 = 100.0_dp / p3
      end if
      s0 = 0.0_dp
      s1 = 0.0_dp
      s2 = 0.0_dp
      s3 = 0.0_dp
      do j = 1, optInTimePeriod - 1
         value = inReal((b + j))
         if (value > p0) then
            p0 = value
            c0 = 0.0_dp
            if (p0 /= 0.0_dp) then
               c0 = 100.0_dp / p0
            end if
         end if
         drawdown = (value - p0) * c0
         s0 = s0 + (drawdown * drawdown)
         value = inReal(((b + j) + 1))
         if (value > p1) then
            p1 = value
            c1 = 0.0_dp
            if (p1 /= 0.0_dp) then
               c1 = 100.0_dp / p1
            end if
         end if
         drawdown = (value - p1) * c1
         s1 = s1 + (drawdown * drawdown)
         value = inReal(((b + j) + 2))
         if (value > p2) then
            p2 = value
            c2 = 0.0_dp
            if (p2 /= 0.0_dp) then
               c2 = 100.0_dp / p2
            end if
         end if
         drawdown = (value - p2) * c2
         s2 = s2 + (drawdown * drawdown)
         value = inReal(((b + j) + 3))
         if (value > p3) then
            p3 = value
            c3 = 0.0_dp
            if (p3 /= 0.0_dp) then
               c3 = 100.0_dp / p3
            end if
         end if
         drawdown = (value - p3) * c3
         s3 = s3 + (drawdown * drawdown)
      end do
      outReal(outIdx) = sqrt((s0 / optInTimePeriod))
      outReal((outIdx + 1)) = sqrt((s1 / optInTimePeriod))
      outReal((outIdx + 2)) = sqrt((s2 / optInTimePeriod))
      outReal((outIdx + 3)) = sqrt((s3 / optInTimePeriod))
      outIdx = outIdx + 4
      today = today + 4
   end do
   do while (today <= endIdx)
      peak = 0.0_dp
      scale = 0.0_dp
      sumSq = 0.0_dp
      i = optInTimePeriod
      do
         ta_cond = i /= 0
         i = i - 1
         if (.not. ta_cond) exit
         value = inReal((today - i))
         if ((i == (optInTimePeriod - 1)) .or. (value > peak)) then
            peak = value
            scale = 0.0_dp
            if (peak /= 0.0_dp) then
               scale = 100.0_dp / peak
            end if
         end if
         drawdown = (value - peak) * scale
         sumSq = sumSq + (drawdown * drawdown)
      end do
      outReal(outIdx) = sqrt((sumSq / optInTimePeriod))
      outIdx = outIdx + 1
      today = today + 1
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_ULCER

end module ta_func_ulcer
