!> Rolling Sortino Ratio (Statistic Functions): TA-Lib's TA_SORTINO,
!> translated from its C source (src/ta_func/ta_SORTINO.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_sortino
use ta_common
use ta_defs
implicit none
private
public :: TA_SORTINO_Lookback, TA_SORTINO

contains

integer function TA_SORTINO_Lookback(optInTimePeriod, optInMAR, optInAnnualization) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInMAR
   real(dp), value :: optInAnnualization
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInMAR == (-4e+37_dp)) then
      optInMAR = 0
   else if (.not. ((optInMAR >= (-3e+37_dp)) .and. (optInMAR <= 3e+37_dp))) then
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
end function TA_SORTINO_Lookback

integer function TA_SORTINO(startIdx, endIdx, inReal, optInTimePeriod, optInMAR, optInAnnualization, outBegIdx, outNBElement,  &
   outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInMAR
   real(dp), value :: optInAnnualization
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: periodTotal
   real(dp) :: downTotal
   real(dp) :: absTotal
   real(dp) :: peakDown
   real(dp) :: peakAbs
   real(dp) :: windowTotal
   real(dp) :: windowDown
   real(dp) :: windowAbs
   real(dp) :: price
   real(dp) :: prevPrice
   real(dp) :: trailingPrevPrice
   real(dp) :: windowPrevPrice
   real(dp) :: ret
   real(dp) :: dev
   real(dp) :: invPeriod
   real(dp) :: sqrtAnnual
   real(dp) :: excess
   real(dp) :: ratio
   integer :: i
   integer :: j
   integer :: outIdx
   integer :: trailingIdx
   integer :: windowStart
   integer :: barsSinceReseed
   integer :: nbBelow
   integer :: nbAbove
   integer :: windowBelow
   integer :: windowAbove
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
   if (optInMAR == (-4e+37_dp)) then
      optInMAR = 0
   else if (.not. ((optInMAR >= (-3e+37_dp)) .and. (optInMAR <= 3e+37_dp))) then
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
   invPeriod = 1.0_dp / real(optInTimePeriod, dp)
   sqrtAnnual = sqrt(optInAnnualization)
   trailingIdx = startIdx - optInTimePeriod
   prevPrice = inReal(trailingIdx)
   periodTotal = 0.0_dp
   downTotal = 0.0_dp
   absTotal = 0.0_dp
   nbBelow = 0
   nbAbove = 0
   do j = (trailingIdx + 1), startIdx - 1
      price = inReal(j)
      ret = 0.0_dp
      if (prevPrice /= 0.0_dp) then
         ret = (price - prevPrice) / prevPrice
      end if
      prevPrice = price
      periodTotal = periodTotal + ret
      absTotal = absTotal + abs(ret)
      dev = ret - optInMAR
      if (dev < 0.0_dp) then
         downTotal = downTotal + (dev * dev)
         nbBelow = nbBelow + 1
      else if (dev > 0.0_dp) then
         nbAbove = nbAbove + 1
      end if
   end do
   i = startIdx
   outIdx = 0
   barsSinceReseed = 32 * optInTimePeriod
   peakDown = downTotal
   peakAbs = absTotal
   do
      price = inReal(i)
      ret = 0.0_dp
      if (prevPrice /= 0.0_dp) then
         ret = (price - prevPrice) / prevPrice
      end if
      prevPrice = price
      periodTotal = periodTotal + ret
      absTotal = absTotal + abs(ret)
      dev = ret - optInMAR
      if (dev < 0.0_dp) then
         downTotal = downTotal + (dev * dev)
         nbBelow = nbBelow + 1
      else if (dev > 0.0_dp) then
         nbAbove = nbAbove + 1
      end if
      peakDown = merge(downTotal, peakDown, (downTotal > peakDown))
      peakAbs = merge(absTotal, peakAbs, (absTotal > peakAbs))
      windowTotal = periodTotal
      windowDown = downTotal
      windowAbs = absTotal
      windowBelow = nbBelow
      windowAbove = nbAbove
      trailingPrevPrice = inReal(trailingIdx)
      trailingIdx = trailingIdx + 1
      price = inReal(trailingIdx)
      ret = 0.0_dp
      if (trailingPrevPrice /= 0.0_dp) then
         ret = (price - trailingPrevPrice) / trailingPrevPrice
      end if
      periodTotal = periodTotal - ret
      absTotal = absTotal - abs(ret)
      dev = ret - optInMAR
      if (dev < 0.0_dp) then
         downTotal = downTotal - (dev * dev)
         nbBelow = nbBelow - 1
      else if (dev > 0.0_dp) then
         nbAbove = nbAbove - 1
      end if
      barsSinceReseed = barsSinceReseed - 1
      if (((windowDown < (0.01_dp * peakDown)) .or. (windowAbs < (0.01_dp * peakAbs))) .or. (barsSinceReseed <= 0)) then
         barsSinceReseed = 32 * optInTimePeriod
         windowStart = (i - optInTimePeriod) + 1
         windowPrevPrice = inReal((windowStart - 1))
         windowTotal = 0.0_dp
         windowDown = 0.0_dp
         windowAbs = 0.0_dp
         do j = windowStart, i
            price = inReal(j)
            ret = 0.0_dp
            if (windowPrevPrice /= 0.0_dp) then
               ret = (price - windowPrevPrice) / windowPrevPrice
            end if
            windowPrevPrice = price
            windowTotal = windowTotal + ret
            windowAbs = windowAbs + abs(ret)
            dev = ret - optInMAR
            if (dev < 0.0_dp) then
               windowDown = windowDown + (dev * dev)
            end if
         end do
         peakDown = windowDown
         peakAbs = windowAbs
         price = inReal(windowStart)
         ret = 0.0_dp
         if (inReal((windowStart - 1)) /= 0.0_dp) then
            ret = (price - inReal((windowStart - 1))) / inReal((windowStart - 1))
         end if
         periodTotal = windowTotal - ret
         absTotal = windowAbs - abs(ret)
         downTotal = windowDown
         dev = ret - optInMAR
         if (dev < 0.0_dp) then
            downTotal = downTotal - (dev * dev)
         end if
      end if
      excess = (windowTotal * invPeriod) - optInMAR
      if (windowBelow == 0) then
         windowDown = 0.0_dp
         excess = real(windowAbove, dp)
      end if
      ratio = excess / sqrt((windowDown * invPeriod))
      outReal(outIdx) = sqrtAnnual * ratio
      outIdx = outIdx + 1
      i = i + 1
      if (.not. (i <= endIdx)) exit
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_SORTINO

end module ta_func_sortino
