!> Rolling Skewness (Statistic Functions): TA-Lib's TA_SKEW,
!> translated from its C source (src/ta_func/ta_SKEW.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_skew
use ta_common
use ta_defs
implicit none
private
public :: TA_SKEW_Lookback, TA_SKEW

contains

integer function TA_SKEW_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 30
   else if ((optInTimePeriod < 3) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_SKEW_Lookback

integer function TA_SKEW(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: tempReal
   real(dp) :: shift
   real(dp) :: total1
   real(dp) :: total2
   real(dp) :: total3
   real(dp) :: dev
   real(dp) :: dev2
   real(dp) :: residue
   real(dp) :: residueSq
   real(dp) :: moment2
   real(dp) :: moment3
   real(dp) :: dPeriod
   real(dp) :: coef
   real(dp) :: invPeriod
   real(dp) :: skewness
   real(dp) :: peak2
   real(dp) :: denominator
   integer :: i
   integer :: j
   integer :: outIdx
   integer :: trailingIdx
   integer :: windowStart
   integer :: nbInitialElementNeeded
   integer :: barsSinceReseed
   integer :: reseedPeriod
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
      optInTimePeriod = 30
   else if ((optInTimePeriod < 3) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   nbInitialElementNeeded = optInTimePeriod - 1
   if (startIdx < nbInitialElementNeeded) then
      startIdx = nbInitialElementNeeded
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   dPeriod = real(optInTimePeriod, dp)
   coef = (dPeriod * sqrt((dPeriod - 1.0_dp))) / (dPeriod - 2.0_dp)
   invPeriod = 1.0_dp / dPeriod
   reseedPeriod = 32 * optInTimePeriod
   trailingIdx = startIdx - nbInitialElementNeeded
   shift = inReal(trailingIdx)
   total1 = 0.0_dp
   total2 = 0.0_dp
   total3 = 0.0_dp
   do j = trailingIdx, startIdx - 1
      dev = inReal(j) - shift
      dev2 = dev * dev
      total1 = total1 + dev
      total2 = total2 + dev2
      total3 = total3 + (dev2 * dev)
   end do
   i = startIdx
   outIdx = 0
   barsSinceReseed = reseedPeriod
   peak2 = total2
   do
      dev = inReal(i) - shift
      dev2 = dev * dev
      total1 = total1 + dev
      total2 = total2 + dev2
      total3 = total3 + (dev2 * dev)
      if (total2 > peak2) then
         peak2 = total2
      end if
      residue = total1 * invPeriod
      residueSq = residue * residue
      moment2 = total2 - (dPeriod * residueSq)
      moment3 = ieee_fma(((2.0_dp * dPeriod) * residueSq), residue, (total3 - ((3.0_dp * residue) * total2)))
      barsSinceReseed = barsSinceReseed - 1
      if ((moment2 < (0.01_dp * peak2)) .or. (barsSinceReseed <= 0)) then
         barsSinceReseed = reseedPeriod
         windowStart = i - nbInitialElementNeeded
         tempReal = 0.0_dp
         do j = windowStart, i
            tempReal = tempReal + inReal(j)
         end do
         shift = tempReal * invPeriod
         total1 = 0.0_dp
         total2 = 0.0_dp
         total3 = 0.0_dp
         do j = windowStart, i
            dev = inReal(j) - shift
            dev2 = dev * dev
            total1 = total1 + dev
            total2 = total2 + dev2
            total3 = total3 + (dev2 * dev)
         end do
         residue = total1 * invPeriod
         residueSq = residue * residue
         moment2 = total2 - (dPeriod * residueSq)
         moment3 = ieee_fma(((2.0_dp * dPeriod) * residueSq), residue, (total3 - ((3.0_dp * residue) * total2)))
         if (moment2 < (0.01_dp * total2)) then
            shift = shift + residue
            total1 = 0.0_dp
            total2 = 0.0_dp
            total3 = 0.0_dp
            do j = windowStart, i
               dev = inReal(j) - shift
               dev2 = dev * dev
               total1 = total1 + dev
               total2 = total2 + dev2
               total3 = total3 + (dev2 * dev)
            end do
            residue = total1 * invPeriod
            residueSq = residue * residue
            moment2 = total2 - (dPeriod * residueSq)
            moment3 = ieee_fma(((2.0_dp * dPeriod) * residueSq), residue, (total3 - ((3.0_dp * residue) * total2)))
         end if
         peak2 = total2
      end if
      denominator = moment2 * sqrt(moment2)
      if (denominator < 2.2250738585072014e-308_dp) then
         skewness = 0.0_dp
      else
         skewness = (coef * moment3) / denominator
      end if
      dev = inReal(trailingIdx) - shift
      dev2 = dev * dev
      total1 = total1 - dev
      total2 = total2 - dev2
      total3 = total3 - (dev2 * dev)
      trailingIdx = trailingIdx + 1
      outReal(outIdx) = skewness
      outIdx = outIdx + 1
      i = i + 1
      if (.not. (i <= endIdx)) exit
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_SKEW

end module ta_func_skew
