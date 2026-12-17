!> Elder's Force Index (Volume Indicators): TA-Lib's TA_EFI,
!> translated from its C source (src/ta_func/ta_EFI.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_efi
use ta_common
use ta_defs
use ta_func_ema
implicit none
private
public :: TA_EFI_Lookback, TA_EFI

contains

integer function TA_EFI_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 13
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = 1 + TA_EMA_Lookback(optInTimePeriod)
   return
end function TA_EFI_Lookback

integer function TA_EFI(startIdx, endIdx, inClose, inVolume, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inClose(0:)
   real(dp), intent(in) :: inVolume(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: emaBeta
   real(dp) :: optInK_1
   real(dp) :: tempReal
   real(dp) :: prevMA
   real(dp) :: prevClose
   real(dp) :: force
   integer :: i
   integer :: today
   integer :: outIdx
   integer :: lookbackTotal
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
      optInTimePeriod = 13
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_EFI_Lookback(optInTimePeriod)
   emaBeta = real((optInTimePeriod - 1), dp) / real((optInTimePeriod + 1), dp)
   optInK_1 = 1.0_dp - emaBeta
   if (emaBeta < 0.5_dp) then
      emaBeta = 1.0_dp - optInK_1
   end if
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
      outIdx = 0
      today = startIdx
      prevClose = inClose((today - 1))
      do while (today <= endIdx)
         force = (inClose(today) - prevClose) * inVolume(today)
         prevClose = inClose(today)
         outReal(outIdx) = force
         outIdx = outIdx + 1
         today = today + 1
      end do
      outNBElement = outIdx
      ta_ret = TA_SUCCESS
      return
   end if
   outBegIdx = startIdx
   if (TA_Globals%emaVariation == TA_EMAVariation_FIRST_BAR_SEED) then
      prevClose = inClose(0)
      force = (inClose(1) - prevClose) * inVolume(1)
      prevClose = inClose(1)
      prevMA = force
      today = 2
   else
      today = (startIdx - lookbackTotal) + 1
      prevClose = inClose((today - 1))
      i = optInTimePeriod
      tempReal = 0.0_dp
      do
         ta_cond = i > 0
         i = i - 1
         if (.not. ta_cond) exit
         force = (inClose(today) - prevClose) * inVolume(today)
         prevClose = inClose(today)
         tempReal = tempReal + force
         today = today + 1
      end do
      prevMA = tempReal / optInTimePeriod
   end if
   do while (today <= startIdx)
      force = (inClose(today) - prevClose) * inVolume(today)
      prevClose = inClose(today)
      prevMA = ieee_fma(emaBeta, prevMA, (optInK_1 * force))
      today = today + 1
   end do
   outReal(0) = prevMA
   outIdx = 1
   do while (today <= endIdx)
      force = (inClose(today) - prevClose) * inVolume(today)
      prevClose = inClose(today)
      prevMA = ieee_fma(emaBeta, prevMA, (optInK_1 * force))
      outReal(outIdx) = prevMA
      outIdx = outIdx + 1
      today = today + 1
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_EFI

end module ta_func_efi
