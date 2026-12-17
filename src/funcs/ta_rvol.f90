!> Relative Volume (Volume Indicators): TA-Lib's TA_RVOL,
!> translated from its C source (src/ta_func/ta_RVOL.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_rvol
use ta_common
use ta_defs
implicit none
private
public :: TA_RVOL_Lookback, TA_RVOL

contains

integer function TA_RVOL_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_RVOL_Lookback

integer function TA_RVOL(startIdx, endIdx, inVolume, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inVolume(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: periodTotal
   real(dp) :: baseline
   real(dp) :: todayVolume
   real(dp) :: trailingVolume
   integer :: i
   integer :: outIdx
   integer :: trailingIdx
   integer :: lookbackTotal
   integer :: nullRun
   integer :: liveIn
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
      optInTimePeriod = 20
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = optInTimePeriod
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   periodTotal = 0.0_dp
   trailingIdx = startIdx - lookbackTotal
   nullRun = 0
   i = trailingIdx
   do while (i < startIdx)
      periodTotal = periodTotal + inVolume(i)
      liveIn = merge(0, 1, (abs(inVolume(i)) <= 0.0_dp))
      nullRun = iand((nullRun + 1), (liveIn - 1))
      i = i + 1
   end do
   outIdx = 0
   do while (i <= endIdx)
      baseline = periodTotal / real(optInTimePeriod, dp)
      trailingVolume = inVolume(trailingIdx)
      trailingIdx = trailingIdx + 1
      todayVolume = inVolume(i)
      i = i + 1
      outReal(outIdx) = todayVolume / baseline
      outIdx = outIdx + 1
      periodTotal = periodTotal - trailingVolume
      periodTotal = periodTotal + todayVolume
      liveIn = merge(0, 1, (abs(todayVolume) <= 0.0_dp))
      nullRun = iand((nullRun + 1), (liveIn - 1))
      if (.not. (.not. (nullRun >= optInTimePeriod))) then
         periodTotal = 0.0_dp
      end if
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_RVOL

end module ta_func_rvol
