!> Historical Volatility (Volatility Indicators): TA-Lib's TA_HV,
!> translated from its C source (src/ta_func/ta_HV.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_hv
use ta_common
use ta_defs
implicit none
private
public :: TA_HV_Lookback, TA_HV

contains

integer function TA_HV_Lookback(optInTimePeriod, optInAnnualization) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInAnnualization
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInAnnualization == (-4e+37_dp)) then
      optInAnnualization = 252
   else if (.not. ((optInAnnualization >= 0e0_dp) .and. (optInAnnualization <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_HV_Lookback

integer function TA_HV(startIdx, endIdx, inReal, optInTimePeriod, optInAnnualization, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInAnnualization
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: shift
   real(dp) :: periodTotal1
   real(dp) :: periodTotal2
   real(dp) :: peakTotal2
   real(dp) :: price
   real(dp) :: prevPrice
   real(dp) :: trailingPrevPrice
   real(dp) :: windowPrevPrice
   real(dp) :: ret
   real(dp) :: dev
   real(dp) :: dPeriod
   real(dp) :: invPeriod
   real(dp) :: meanDev
   real(dp) :: moment2
   real(dp) :: sqrtAnnual
   integer :: i
   integer :: j
   integer :: outIdx
   integer :: trailingIdx
   integer :: windowStart
   integer :: barsSinceReseed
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
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInAnnualization == (-4e+37_dp)) then
      optInAnnualization = 252
   else if (.not. ((optInAnnualization >= 0e0_dp) .and. (optInAnnualization <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (startIdx < optInTimePeriod) then
      startIdx = optInTimePeriod
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   dPeriod = real(optInTimePeriod, dp)
   invPeriod = 1.0_dp / dPeriod
   sqrtAnnual = sqrt(optInAnnualization)
   trailingIdx = startIdx - optInTimePeriod
   prevPrice = inReal(trailingIdx)
   price = inReal((trailingIdx + 1))
   ret = 0.0_dp
   if ((price > 0.0_dp) .and. (prevPrice > 0.0_dp)) then
      ret = log((price / prevPrice))
   end if
   shift = ret
   periodTotal1 = 0.0_dp
   periodTotal2 = 0.0_dp
   do j = (trailingIdx + 1), startIdx - 1
      price = inReal(j)
      ret = 0.0_dp
      if ((price > 0.0_dp) .and. (prevPrice > 0.0_dp)) then
         ret = log((price / prevPrice))
      end if
      prevPrice = price
      dev = ret - shift
      periodTotal1 = periodTotal1 + dev
      periodTotal2 = periodTotal2 + (dev * dev)
   end do
   i = startIdx
   outIdx = 0
   barsSinceReseed = 32 * optInTimePeriod
   peakTotal2 = periodTotal2
   do
      price = inReal(i)
      ret = 0.0_dp
      if ((price > 0.0_dp) .and. (prevPrice > 0.0_dp)) then
         ret = log((price / prevPrice))
      end if
      prevPrice = price
      dev = ret - shift
      periodTotal1 = periodTotal1 + dev
      periodTotal2 = periodTotal2 + (dev * dev)
      peakTotal2 = merge(periodTotal2, peakTotal2, (periodTotal2 > peakTotal2))
      meanDev = periodTotal1 * invPeriod
      moment2 = periodTotal2 - (meanDev * periodTotal1)
      trailingPrevPrice = inReal(trailingIdx)
      trailingIdx = trailingIdx + 1
      price = inReal(trailingIdx)
      ret = 0.0_dp
      if ((price > 0.0_dp) .and. (trailingPrevPrice > 0.0_dp)) then
         ret = log((price / trailingPrevPrice))
      end if
      dev = ret - shift
      periodTotal1 = periodTotal1 - dev
      periodTotal2 = periodTotal2 - (dev * dev)
      barsSinceReseed = barsSinceReseed - 1
      if ((moment2 < (0.01_dp * peakTotal2)) .or. (barsSinceReseed <= 0)) then
         barsSinceReseed = 32 * optInTimePeriod
         windowStart = (i - optInTimePeriod) + 1
         windowPrevPrice = inReal((windowStart - 1))
         dev = 0.0_dp
         do j = windowStart, i
            price = inReal(j)
            ret = 0.0_dp
            if ((price > 0.0_dp) .and. (windowPrevPrice > 0.0_dp)) then
               ret = log((price / windowPrevPrice))
            end if
            windowPrevPrice = price
            dev = dev + ret
         end do
         shift = dev * invPeriod
         windowPrevPrice = inReal((windowStart - 1))
         periodTotal1 = 0.0_dp
         periodTotal2 = 0.0_dp
         do j = windowStart, i
            price = inReal(j)
            ret = 0.0_dp
            if ((price > 0.0_dp) .and. (windowPrevPrice > 0.0_dp)) then
               ret = log((price / windowPrevPrice))
            end if
            windowPrevPrice = price
            dev = ret - shift
            periodTotal1 = periodTotal1 + dev
            periodTotal2 = periodTotal2 + (dev * dev)
         end do
         meanDev = periodTotal1 * invPeriod
         moment2 = periodTotal2 - (meanDev * periodTotal1)
         if (moment2 < (0.000001_dp * periodTotal2)) then
            shift = ret
            windowPrevPrice = inReal((windowStart - 1))
            periodTotal1 = 0.0_dp
            periodTotal2 = 0.0_dp
            do j = windowStart, i
               price = inReal(j)
               ret = 0.0_dp
               if ((price > 0.0_dp) .and. (windowPrevPrice > 0.0_dp)) then
                  ret = log((price / windowPrevPrice))
               end if
               windowPrevPrice = price
               dev = ret - shift
               periodTotal1 = periodTotal1 + dev
               periodTotal2 = periodTotal2 + (dev * dev)
            end do
            meanDev = periodTotal1 * invPeriod
            moment2 = periodTotal2 - (meanDev * periodTotal1)
         end if
         peakTotal2 = periodTotal2
         price = inReal(windowStart)
         ret = 0.0_dp
         if ((price > 0.0_dp) .and. (inReal((windowStart - 1)) > 0.0_dp)) then
            ret = log((price / inReal((windowStart - 1))))
         end if
         dev = ret - shift
         periodTotal1 = periodTotal1 - dev
         periodTotal2 = periodTotal2 - (dev * dev)
      end if
      outReal(outIdx) = merge((sqrtAnnual * sqrt((moment2 / (dPeriod - 1.0_dp)))), 0.0_dp, (moment2 > 0.0_dp))
      outIdx = outIdx + 1
      i = i + 1
      if (.not. (i <= endIdx)) exit
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_HV

end module ta_func_hv
