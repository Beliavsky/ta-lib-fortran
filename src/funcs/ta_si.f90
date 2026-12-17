!> Wilder Swing Index (Momentum Indicators): TA-Lib's TA_SI,
!> translated from its C source (src/ta_func/ta_SI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_si
use ta_common
use ta_defs
implicit none
private
public :: TA_SI_Lookback, TA_SI

contains

integer function TA_SI_Lookback(optInLimitMove) result(ta_ret)
   real(dp), value :: optInLimitMove
   ta_ret = 0
   if (optInLimitMove == (-4e+37_dp)) then
      optInLimitMove = 3
   else if (.not. ((optInLimitMove >= 1e-8_dp) .and. (optInLimitMove <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = 1
   return
end function TA_SI_Lookback

integer function TA_SI(startIdx, endIdx, inOpen, inHigh, inLow, inClose, optInLimitMove, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inOpen(0:)
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   real(dp), value :: optInLimitMove
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: i
   integer :: outIdx
   integer :: lookbackTotal
   real(dp) :: prevClose
   real(dp) :: prevBody
   real(dp) :: tempOpen
   real(dp) :: tempHigh
   real(dp) :: tempLow
   real(dp) :: tempClose
   real(dp) :: body
   real(dp) :: n
   real(dp) :: up
   real(dp) :: dn
   real(dp) :: rg
   real(dp) :: k
   real(dp) :: r
   real(dp) :: swing
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInLimitMove == (-4e+37_dp)) then
      optInLimitMove = 3
   else if (.not. ((optInLimitMove >= 1e-8_dp) .and. (optInLimitMove <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_SI_Lookback(optInLimitMove)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   prevClose = inClose((startIdx - 1))
   prevBody = prevClose - inOpen((startIdx - 1))
   outIdx = 0
   do i = startIdx, endIdx
      tempOpen = inOpen(i)
      tempHigh = inHigh(i)
      tempLow = inLow(i)
      tempClose = inClose(i)
      body = tempClose - tempOpen
      n = tempClose - prevClose
      n = n + (0.5_dp * body)
      n = n + (0.25_dp * prevBody)
      up = abs((tempHigh - prevClose))
      dn = abs((tempLow - prevClose))
      rg = abs((tempHigh - tempLow))
      k = merge(up, dn, (up > dn))
      r = merge((up - (0.5_dp * dn)), (dn - (0.5_dp * up)), ((up - (0.5_dp * dn)) > (dn - (0.5_dp * up))))
      r = merge(r, rg, (r > rg))
      r = r + (0.25_dp * abs(prevBody))
      if (r == 0.0_dp) then
         swing = 0.0_dp
      else
         swing = (50.0_dp * (n / r)) * (k / optInLimitMove)
      end if
      outReal(outIdx) = swing
      outIdx = outIdx + 1
      prevClose = tempClose
      prevBody = body
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_SI

end module ta_func_si
