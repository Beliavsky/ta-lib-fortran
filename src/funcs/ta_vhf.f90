!> Vertical Horizontal Filter (Momentum Indicators): TA-Lib's TA_VHF,
!> translated from its C source (src/ta_func/ta_VHF.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_vhf
use ta_common
use ta_defs
implicit none
private
public :: TA_VHF_Lookback, TA_VHF

contains

integer function TA_VHF_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 28
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_VHF_Lookback

integer function TA_VHF(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: today
   integer :: outIdx
   integer :: lookbackTotal
   integer :: i
   real(dp) :: highest
   real(dp) :: lowest
   real(dp) :: sumChange
   real(dp) :: prev
   real(dp) :: tempReal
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
      optInTimePeriod = 28
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_VHF_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   outIdx = 0
   today = startIdx
   do while (today <= endIdx)
      highest = inReal(today)
      lowest = highest
      prev = highest
      sumChange = 0.0_dp
      do i = optInTimePeriod, 0, -1
         tempReal = inReal((today - i))
         if (i < optInTimePeriod) then
            sumChange = sumChange + abs((tempReal - prev))
            if (tempReal > highest) then
               highest = tempReal
            end if
            if (tempReal < lowest) then
               lowest = tempReal
            end if
         end if
         prev = tempReal
      end do
      if (sumChange > 0.0_dp) then
         outReal(outIdx) = (highest - lowest) / sumChange
      else
         outReal(outIdx) = 0.0_dp
      end if
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_VHF

end module ta_func_vhf
