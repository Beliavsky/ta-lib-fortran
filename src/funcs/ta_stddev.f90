!> Standard Deviation (Statistic Functions): TA-Lib's TA_STDDEV,
!> translated from its C source (src/ta_func/ta_STDDEV.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_stddev
use ta_common
use ta_defs
use ta_func_var
implicit none
private
public :: TA_STDDEV_Lookback, TA_STDDEV

contains

integer function TA_STDDEV_Lookback(optInTimePeriod, optInNbDev) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInNbDev
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 5
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInNbDev == (-4e+37_dp)) then
      optInNbDev = 1
   else if (.not. ((optInNbDev >= (-3e+37_dp)) .and. (optInNbDev <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_VAR_Lookback(optInTimePeriod, optInNbDev)
   return
end function TA_STDDEV_Lookback

integer function TA_STDDEV(startIdx, endIdx, inReal, optInTimePeriod, optInNbDev, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInNbDev
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: i
   integer :: retCode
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
      optInTimePeriod = 5
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInNbDev == (-4e+37_dp)) then
      optInNbDev = 1
   else if (.not. ((optInNbDev >= (-3e+37_dp)) .and. (optInNbDev <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (TA_STDDEV_Lookback(optInTimePeriod, optInNbDev) > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   retCode = TA_VAR(startIdx, endIdx, inReal, optInTimePeriod, 1.0_dp, outBegIdx, outNBElement, outReal)
   if (retCode /= TA_SUCCESS) then
      ta_ret = retCode
      return
   end if
   if (optInNbDev /= 1.0_dp) then
      do i = 0, outNBElement - 1
         outReal(i) = sqrt(outReal(i)) * optInNbDev
      end do
   else
      do i = 0, outNBElement - 1
         outReal(i) = sqrt(outReal(i))
      end do
   end if
   ta_ret = TA_SUCCESS
   return
end function TA_STDDEV

end module ta_func_stddev
