!> McGinley Dynamic (Overlap Studies): TA-Lib's TA_MCGD,
!> translated from its C source (src/ta_func/ta_MCGD.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_mcgd
use ta_common
use ta_defs
implicit none
private
public :: TA_MCGD_Lookback, TA_MCGD

contains

integer function TA_MCGD_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = (optInTimePeriod - 1) + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_MCGD), merge(((5 * 4) * optInTimePeriod), ((5 *  &
      8) * optInTimePeriod), (TA_Globals%unstablePeriod(TA_FUNC_UNST_MCGD) == (100000000 + 4))),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_MCGD) <= 100000000))
   return
end function TA_MCGD_Lookback

integer function TA_MCGD(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: i
   integer :: outIdx
   integer :: today
   integer :: lookbackTotal
   integer :: nbMCGD
   real(dp) :: prevMD
   real(dp) :: tempMD
   real(dp) :: tempReal
   real(dp) :: ratio
   real(dp) :: period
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
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_MCGD_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   period = real(optInTimePeriod, dp)
   today = startIdx - lookbackTotal
   prevMD = inReal(today)
   today = today + 1
   i = lookbackTotal
   do while (i /= 0)
      tempReal = inReal(today)
      ratio = tempReal / prevMD
      tempMD = prevMD + ((tempReal - prevMD) / (period * ((ratio * ratio) * (ratio * ratio))))
      if (ieee_is_finite(tempMD)) then
         prevMD = tempMD
      end if
      today = today + 1
      i = i - 1
   end do
   outIdx = 1
   outReal(0) = prevMD
   nbMCGD = (endIdx - startIdx) + 1
   do
      nbMCGD = nbMCGD - 1
      ta_cond = nbMCGD /= 0
      if (.not. ta_cond) exit
      tempReal = inReal(today)
      ratio = tempReal / prevMD
      tempMD = prevMD + ((tempReal - prevMD) / (period * ((ratio * ratio) * (ratio * ratio))))
      if (ieee_is_finite(tempMD)) then
         prevMD = tempMD
      end if
      outReal(outIdx) = prevMD
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_MCGD

end module ta_func_mcgd
