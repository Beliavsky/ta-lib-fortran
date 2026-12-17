!> Parabolic SAR (Overlap Studies): TA-Lib's TA_SAR,
!> translated from its C source (src/ta_func/ta_SAR.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_sar
use ta_common
use ta_defs
use ta_func_minus_dm
implicit none
private
public :: TA_SAR_Lookback, TA_SAR

contains

integer function TA_SAR_Lookback(optInAcceleration, optInMaximum) result(ta_ret)
   real(dp), value :: optInAcceleration
   real(dp), value :: optInMaximum
   ta_ret = 0
   if (optInAcceleration == (-4e+37_dp)) then
      optInAcceleration = 0.02_dp
   else if (.not. ((optInAcceleration >= 0e0_dp) .and. (optInAcceleration <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInMaximum == (-4e+37_dp)) then
      optInMaximum = 0.2_dp
   else if (.not. ((optInMaximum >= 0e0_dp) .and. (optInMaximum <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = 1
   return
end function TA_SAR_Lookback

integer function TA_SAR(startIdx, endIdx, inHigh, inLow, optInAcceleration, optInMaximum, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), value :: optInAcceleration
   real(dp), value :: optInMaximum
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
   real(dp) :: af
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
   if (optInAcceleration == (-4e+37_dp)) then
      optInAcceleration = 0.02_dp
   else if (.not. ((optInAcceleration >= 0e0_dp) .and. (optInAcceleration <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInMaximum == (-4e+37_dp)) then
      optInMaximum = 0.2_dp
   else if (.not. ((optInMaximum >= 0e0_dp) .and. (optInMaximum <= 3e+37_dp))) then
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
   af = optInAcceleration
   if (af > optInMaximum) then
      optInAcceleration = optInMaximum
      af = optInAcceleration
   end if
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
   outBegIdx = startIdx
   outIdx = 0
   todayIdx = startIdx
   newHigh = inHigh((todayIdx - 1))
   newLow = inLow((todayIdx - 1))
   if (isLong == 1) then
      ep = inHigh(todayIdx)
      sar = newLow
   else
      ep = inLow(todayIdx)
      sar = newHigh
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
            outReal(outIdx) = sar
            outIdx = outIdx + 1
            af = optInAcceleration
            ep = newLow
            sar = ieee_fma(af, (ep - sar), sar)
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
               af = af + optInAcceleration
               if (af > optInMaximum) then
                  af = optInMaximum
               end if
            end if
            sar = ieee_fma(af, (ep - sar), sar)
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
         outReal(outIdx) = sar
         outIdx = outIdx + 1
         af = optInAcceleration
         ep = newHigh
         sar = ieee_fma(af, (ep - sar), sar)
         if (sar > prevLow) then
            sar = prevLow
         end if
         if (sar > newLow) then
            sar = newLow
         end if
      else
         outReal(outIdx) = sar
         outIdx = outIdx + 1
         if (newLow < ep) then
            ep = newLow
            af = af + optInAcceleration
            if (af > optInMaximum) then
               af = optInMaximum
            end if
         end if
         sar = ieee_fma(af, (ep - sar), sar)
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
end function TA_SAR

end module ta_func_sar
