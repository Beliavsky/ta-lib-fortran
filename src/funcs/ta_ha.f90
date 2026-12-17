!> Heikin-Ashi Candles (Price Transform): TA-Lib's TA_HA,
!> translated from its C source (src/ta_func/ta_HA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_ha
use ta_common
use ta_defs
implicit none
private
public :: TA_HA_Lookback, TA_HA

contains

integer function TA_HA_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_HA), merge((((13 * 10) + 8) / 9), (((13 * 19) + 8) / 9),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_HA) == (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_HA) <= 100000000))
   return
end function TA_HA_Lookback

integer function TA_HA(startIdx, endIdx, inOpen, inHigh, inLow, inClose, outBegIdx, outNBElement, outHAOpen, outHAHigh, outHALow,  &
   outHAClose) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inOpen(0:)
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outHAOpen(0:)
   real(dp), intent(inout) :: outHAHigh(0:)
   real(dp), intent(inout) :: outHALow(0:)
   real(dp), intent(inout) :: outHAClose(0:)
   integer :: i
   integer :: outIdx
   integer :: today
   integer :: lookbackTotal
   real(dp) :: haOpen
   real(dp) :: haClose
   real(dp) :: haHigh
   real(dp) :: haLow
   real(dp) :: tempOpen
   real(dp) :: tempHigh
   real(dp) :: tempLow
   real(dp) :: tempClose
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_HA_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   today = startIdx - lookbackTotal
   haOpen = (inOpen(today) + inClose(today)) / 2.0_dp
   haClose = (((inOpen(today) + inHigh(today)) + inLow(today)) + inClose(today)) / 4.0_dp
   today = today + 1
   i = lookbackTotal
   do while (i /= 0)
      haOpen = (haOpen + haClose) / 2.0_dp
      haClose = (((inOpen(today) + inHigh(today)) + inLow(today)) + inClose(today)) / 4.0_dp
      today = today + 1
      i = i - 1
   end do
   tempHigh = inHigh(startIdx)
   tempLow = inLow(startIdx)
   haHigh = tempHigh
   if (haOpen > haHigh) then
      haHigh = haOpen
   end if
   if (haClose > haHigh) then
      haHigh = haClose
   end if
   haLow = tempLow
   if (haOpen < haLow) then
      haLow = haOpen
   end if
   if (haClose < haLow) then
      haLow = haClose
   end if
   outHAOpen(0) = haOpen
   outHAHigh(0) = haHigh
   outHALow(0) = haLow
   outHAClose(0) = haClose
   outIdx = 1
   do while (today <= endIdx)
      tempOpen = inOpen(today)
      tempHigh = inHigh(today)
      tempLow = inLow(today)
      tempClose = inClose(today)
      haOpen = (haOpen + haClose) / 2.0_dp
      haClose = (((tempOpen + tempHigh) + tempLow) + tempClose) / 4.0_dp
      haHigh = tempHigh
      if (haOpen > haHigh) then
         haHigh = haOpen
      end if
      if (haClose > haHigh) then
         haHigh = haClose
      end if
      haLow = tempLow
      if (haOpen < haLow) then
         haLow = haOpen
      end if
      if (haClose < haLow) then
         haLow = haClose
      end if
      outHAOpen(outIdx) = haOpen
      outHAHigh(outIdx) = haHigh
      outHALow(outIdx) = haLow
      outHAClose(outIdx) = haClose
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_HA

end module ta_func_ha
