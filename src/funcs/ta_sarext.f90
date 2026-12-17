!> Parabolic SAR - Extended (Overlap Studies): TA-Lib's TA_SAREXT,
!> translated from its C source (src/ta_func/ta_SAREXT.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_sarext
use ta_common
use ta_defs
use ta_func_minus_dm
implicit none
private
public :: TA_SAREXT_Lookback, TA_SAREXT

contains

integer function TA_SAREXT_Lookback(optInStartValue, optInOffsetOnReverse, optInAccelerationInitLong, optInAccelerationLong,  &
   optInAccelerationMaxLong, optInAccelerationInitShort, optInAccelerationShort, optInAccelerationMaxShort) result(ta_ret)
   real(dp), value :: optInStartValue
   real(dp), value :: optInOffsetOnReverse
   real(dp), value :: optInAccelerationInitLong
   real(dp), value :: optInAccelerationLong
   real(dp), value :: optInAccelerationMaxLong
   real(dp), value :: optInAccelerationInitShort
   real(dp), value :: optInAccelerationShort
   real(dp), value :: optInAccelerationMaxShort
   ta_ret = 0
   if (optInStartValue == (-4e+37_dp)) then
      optInStartValue = 0
   else if (.not. ((optInStartValue >= (-3e+37_dp)) .and. (optInStartValue <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInOffsetOnReverse == (-4e+37_dp)) then
      optInOffsetOnReverse = 0
   else if (.not. ((optInOffsetOnReverse >= 0e0_dp) .and. (optInOffsetOnReverse <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInAccelerationInitLong == (-4e+37_dp)) then
      optInAccelerationInitLong = 0.02_dp
   else if (.not. ((optInAccelerationInitLong >= 0e0_dp) .and. (optInAccelerationInitLong <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInAccelerationLong == (-4e+37_dp)) then
      optInAccelerationLong = 0.02_dp
   else if (.not. ((optInAccelerationLong >= 0e0_dp) .and. (optInAccelerationLong <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInAccelerationMaxLong == (-4e+37_dp)) then
      optInAccelerationMaxLong = 0.2_dp
   else if (.not. ((optInAccelerationMaxLong >= 0e0_dp) .and. (optInAccelerationMaxLong <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInAccelerationInitShort == (-4e+37_dp)) then
      optInAccelerationInitShort = 0.02_dp
   else if (.not. ((optInAccelerationInitShort >= 0e0_dp) .and. (optInAccelerationInitShort <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInAccelerationShort == (-4e+37_dp)) then
      optInAccelerationShort = 0.02_dp
   else if (.not. ((optInAccelerationShort >= 0e0_dp) .and. (optInAccelerationShort <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInAccelerationMaxShort == (-4e+37_dp)) then
      optInAccelerationMaxShort = 0.2_dp
   else if (.not. ((optInAccelerationMaxShort >= 0e0_dp) .and. (optInAccelerationMaxShort <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = 1
   return
end function TA_SAREXT_Lookback

integer function TA_SAREXT(startIdx, endIdx, inHigh, inLow, optInStartValue, optInOffsetOnReverse, optInAccelerationInitLong,  &
   optInAccelerationLong, optInAccelerationMaxLong, optInAccelerationInitShort, optInAccelerationShort, optInAccelerationMaxShort, &
   outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), value :: optInStartValue
   real(dp), value :: optInOffsetOnReverse
   real(dp), value :: optInAccelerationInitLong
   real(dp), value :: optInAccelerationLong
   real(dp), value :: optInAccelerationMaxLong
   real(dp), value :: optInAccelerationInitShort
   real(dp), value :: optInAccelerationShort
   real(dp), value :: optInAccelerationMaxShort
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: retCode
   integer :: isLong
   integer :: todayIdx
   integer :: outIdx
   integer :: tempInt
   real(dp) :: newHigh
   real(dp) :: newLow
   real(dp) :: prevHigh
   real(dp) :: prevLow
   real(dp) :: afLong
   real(dp) :: afShort
   real(dp) :: ep
   real(dp) :: sar
   real(dp) :: ep_temp(0:1 - 1)
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInStartValue == (-4e+37_dp)) then
      optInStartValue = 0
   else if (.not. ((optInStartValue >= (-3e+37_dp)) .and. (optInStartValue <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInOffsetOnReverse == (-4e+37_dp)) then
      optInOffsetOnReverse = 0
   else if (.not. ((optInOffsetOnReverse >= 0e0_dp) .and. (optInOffsetOnReverse <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInAccelerationInitLong == (-4e+37_dp)) then
      optInAccelerationInitLong = 0.02_dp
   else if (.not. ((optInAccelerationInitLong >= 0e0_dp) .and. (optInAccelerationInitLong <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInAccelerationLong == (-4e+37_dp)) then
      optInAccelerationLong = 0.02_dp
   else if (.not. ((optInAccelerationLong >= 0e0_dp) .and. (optInAccelerationLong <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInAccelerationMaxLong == (-4e+37_dp)) then
      optInAccelerationMaxLong = 0.2_dp
   else if (.not. ((optInAccelerationMaxLong >= 0e0_dp) .and. (optInAccelerationMaxLong <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInAccelerationInitShort == (-4e+37_dp)) then
      optInAccelerationInitShort = 0.02_dp
   else if (.not. ((optInAccelerationInitShort >= 0e0_dp) .and. (optInAccelerationInitShort <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInAccelerationShort == (-4e+37_dp)) then
      optInAccelerationShort = 0.02_dp
   else if (.not. ((optInAccelerationShort >= 0e0_dp) .and. (optInAccelerationShort <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInAccelerationMaxShort == (-4e+37_dp)) then
      optInAccelerationMaxShort = 0.2_dp
   else if (.not. ((optInAccelerationMaxShort >= 0e0_dp) .and. (optInAccelerationMaxShort <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (startIdx < 1) then
      startIdx = 1
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   afLong = optInAccelerationInitLong
   afShort = optInAccelerationInitShort
   if (afLong > optInAccelerationMaxLong) then
      optInAccelerationInitLong = optInAccelerationMaxLong
      afLong = optInAccelerationInitLong
   end if
   if (optInAccelerationLong > optInAccelerationMaxLong) then
      optInAccelerationLong = optInAccelerationMaxLong
   end if
   if (afShort > optInAccelerationMaxShort) then
      optInAccelerationInitShort = optInAccelerationMaxShort
      afShort = optInAccelerationInitShort
   end if
   if (optInAccelerationShort > optInAccelerationMaxShort) then
      optInAccelerationShort = optInAccelerationMaxShort
   end if
   if (optInStartValue == 0) then
      retCode = TA_MINUS_DM(startIdx, startIdx, inHigh, inLow, 1, tempInt, tempInt, ep_temp)
      if (retCode /= TA_SUCCESS) then
         outBegIdx = 0
         outNBElement = 0
         ta_ret = retCode
         return
      end if
      if (ep_temp(0) > 0) then
         isLong = 0
      else
         isLong = 1
      end if
   else if (optInStartValue > 0) then
      isLong = 1
   else
      isLong = 0
   end if
   outBegIdx = startIdx
   outIdx = 0
   todayIdx = startIdx
   newHigh = inHigh((todayIdx - 1))
   newLow = inLow((todayIdx - 1))
   if (optInStartValue == 0) then
      if (isLong == 1) then
         ep = inHigh(todayIdx)
         sar = newLow
      else
         ep = inLow(todayIdx)
         sar = newHigh
      end if
   else if (optInStartValue > 0) then
      ep = inHigh(todayIdx)
      sar = optInStartValue
   else
      ep = inLow(todayIdx)
      sar = abs(optInStartValue)
   end if
   newLow = inLow(todayIdx)
   newHigh = inHigh(todayIdx)
   do while (todayIdx <= endIdx)
      prevLow = newLow
      prevHigh = newHigh
      newLow = inLow(todayIdx)
      newHigh = inHigh(todayIdx)
      todayIdx = todayIdx + 1
      if (isLong == 1) then
         if (newLow <= sar) then
            isLong = 0
            sar = ep
            if (sar < prevHigh) then
               sar = prevHigh
            end if
            if (sar < newHigh) then
               sar = newHigh
            end if
            if (optInOffsetOnReverse /= 0.0_dp) then
               sar = sar + (sar * optInOffsetOnReverse)
            end if
            outReal(outIdx) = -sar
            outIdx = outIdx + 1
            afShort = optInAccelerationInitShort
            ep = newLow
            sar = ieee_fma(afShort, (ep - sar), sar)
            if (sar < prevHigh) then
               sar = prevHigh
            end if
            if (sar < newHigh) then
               sar = newHigh
            end if
         else
            outReal(outIdx) = sar
            outIdx = outIdx + 1
            if (newHigh > ep) then
               ep = newHigh
               afLong = afLong + optInAccelerationLong
               if (afLong > optInAccelerationMaxLong) then
                  afLong = optInAccelerationMaxLong
               end if
            end if
            sar = ieee_fma(afLong, (ep - sar), sar)
            if (sar > prevLow) then
               sar = prevLow
            end if
            if (sar > newLow) then
               sar = newLow
            end if
         end if
      else if (newHigh >= sar) then
         isLong = 1
         sar = ep
         if (sar > prevLow) then
            sar = prevLow
         end if
         if (sar > newLow) then
            sar = newLow
         end if
         if (optInOffsetOnReverse /= 0.0_dp) then
            sar = sar - (sar * optInOffsetOnReverse)
         end if
         outReal(outIdx) = sar
         outIdx = outIdx + 1
         afLong = optInAccelerationInitLong
         ep = newHigh
         sar = ieee_fma(afLong, (ep - sar), sar)
         if (sar > prevLow) then
            sar = prevLow
         end if
         if (sar > newLow) then
            sar = newLow
         end if
      else
         outReal(outIdx) = -sar
         outIdx = outIdx + 1
         if (newLow < ep) then
            ep = newLow
            afShort = afShort + optInAccelerationShort
            if (afShort > optInAccelerationMaxShort) then
               afShort = optInAccelerationMaxShort
            end if
         end if
         sar = ieee_fma(afShort, (ep - sar), sar)
         if (sar < prevHigh) then
            sar = prevHigh
         end if
         if (sar < newHigh) then
            sar = newHigh
         end if
      end if
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_SAREXT

end module ta_func_sarext
