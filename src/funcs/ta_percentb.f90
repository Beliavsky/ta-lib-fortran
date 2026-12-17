!> Bollinger Bands %B (Volatility Indicators): TA-Lib's TA_PERCENTB,
!> translated from its C source (src/ta_func/ta_PERCENTB.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_percentb
use ta_common
use ta_defs
use ta_func_bbands
use ta_func_ma
use ta_func_var
implicit none
private
public :: TA_PERCENTB_Lookback, TA_PERCENTB

contains

integer function TA_PERCENTB_Lookback(optInTimePeriod, optInNbDevUp, optInNbDevDn, optInMAType) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInNbDevUp
   real(dp), value :: optInNbDevDn
   integer, value :: optInMAType
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 20
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if (optInNbDevUp == (-4e+37_dp)) then
      optInNbDevUp = 2
   else if (.not. ((optInNbDevUp >= (-3e+37_dp)) .and. (optInNbDevUp <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInNbDevDn == (-4e+37_dp)) then
      optInNbDevDn = 2
   else if (.not. ((optInNbDevDn >= (-3e+37_dp)) .and. (optInNbDevDn <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if ((optInMAType == TA_INTEGER_DEFAULT) .or. (optInMAType == TA_MAType_DEFAULT)) then
      optInMAType = 0
   else if ((optInMAType < 0) .or. (optInMAType > 16)) then
      ta_ret = -1
      return
   end if
   ta_ret = TA_BBANDS_Lookback(optInTimePeriod, optInNbDevUp, optInNbDevDn, optInMAType)
   return
end function TA_PERCENTB_Lookback

integer function TA_PERCENTB(startIdx, endIdx, inReal, optInTimePeriod, optInNbDevUp, optInNbDevDn, optInMAType, outBegIdx,  &
   outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInNbDevUp
   real(dp), value :: optInNbDevDn
   integer, value :: optInMAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: retCode
   integer :: i
   integer :: maBegIdx
   integer :: maNbElement
   integer :: xBegIdx
   integer :: xNbElement
   integer :: offsetMA
   integer :: offsetX
   real(dp) :: middle
   real(dp) :: deviation
   real(dp) :: tempReal
   real(dp) :: upper
   real(dp) :: lower
   real(dp) :: den
   real(dp), allocatable :: tempMA(:)
   real(dp), allocatable :: tempX(:)
   real(dp) :: u_mid(0:256 - 1)
   real(dp) :: u_x(0:256 - 1)
   real(dp) :: maTotal
   real(dp) :: shift
   real(dp) :: varTotal1
   real(dp) :: varTotal2
   real(dp) :: meanValue1
   real(dp) :: variance
   real(dp) :: u_invPeriod
   real(dp) :: u_tempReal
   real(dp) :: u_peakTotal2
   integer :: u_i
   integer :: u_j
   integer :: u_k
   integer :: u_outIdx
   integer :: u_tileBase
   integer :: u_tileEnd
   integer :: u_trailingIdx
   integer :: u_windowStart
   integer :: u_lookbackTotal
   integer :: u_barsSinceReseed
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
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInNbDevUp == (-4e+37_dp)) then
      optInNbDevUp = 2
   else if (.not. ((optInNbDevUp >= (-3e+37_dp)) .and. (optInNbDevUp <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInNbDevDn == (-4e+37_dp)) then
      optInNbDevDn = 2
   else if (.not. ((optInNbDevDn >= (-3e+37_dp)) .and. (optInNbDevDn <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInMAType == TA_INTEGER_DEFAULT) .or. (optInMAType == TA_MAType_DEFAULT)) then
      optInMAType = 0
   else if ((optInMAType < 0) .or. (optInMAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInMAType == TA_MAType_SMA) then
      u_lookbackTotal = optInTimePeriod - 1
      if (startIdx < u_lookbackTotal) then
         startIdx = u_lookbackTotal
      end if
      if (startIdx > endIdx) then
         outBegIdx = 0
         outNBElement = 0
         ta_ret = TA_SUCCESS
         return
      end if
      u_invPeriod = 1.0_dp / real(optInTimePeriod, dp)
      u_trailingIdx = startIdx - u_lookbackTotal
      shift = inReal(u_trailingIdx)
      maTotal = 0.0_dp
      varTotal1 = 0.0_dp
      varTotal2 = 0.0_dp
      do u_j = u_trailingIdx, startIdx - 1
         maTotal = maTotal + inReal(u_j)
         u_tempReal = inReal(u_j) - shift
         varTotal1 = varTotal1 + u_tempReal
         u_tempReal = u_tempReal * u_tempReal
         varTotal2 = varTotal2 + u_tempReal
      end do
      u_i = startIdx
      u_outIdx = 0
      u_barsSinceReseed = 32 * optInTimePeriod
      u_peakTotal2 = varTotal2
      do
         if ((endIdx - u_i) > 255) then
            u_tileEnd = u_i + 255
         else
            u_tileEnd = endIdx
         end if
         u_tileBase = u_outIdx
         do
            u_x((u_outIdx - u_tileBase)) = inReal(u_i)
            maTotal = maTotal + inReal(u_i)
            u_tempReal = inReal(u_i) - shift
            varTotal1 = varTotal1 + u_tempReal
            u_tempReal = u_tempReal * u_tempReal
            varTotal2 = varTotal2 + u_tempReal
            u_peakTotal2 = merge(varTotal2, u_peakTotal2, (varTotal2 > u_peakTotal2))
            meanValue1 = varTotal1 * u_invPeriod
            variance = (varTotal2 * u_invPeriod) - (meanValue1 * meanValue1)
            u_mid((u_outIdx - u_tileBase)) = maTotal / optInTimePeriod
            maTotal = maTotal - inReal(u_trailingIdx)
            u_tempReal = inReal(u_trailingIdx) - shift
            varTotal1 = varTotal1 - u_tempReal
            u_tempReal = u_tempReal * u_tempReal
            varTotal2 = varTotal2 - u_tempReal
            u_trailingIdx = u_trailingIdx + 1
            u_barsSinceReseed = u_barsSinceReseed - 1
            if ((variance < (0.000001_dp * (u_peakTotal2 * u_invPeriod))) .or. (u_barsSinceReseed <= 0)) then
               u_barsSinceReseed = 32 * optInTimePeriod
               u_windowStart = u_i - u_lookbackTotal
               u_tempReal = 0.0_dp
               do u_j = u_windowStart, u_i
                  u_tempReal = u_tempReal + inReal(u_j)
               end do
               shift = u_tempReal * u_invPeriod
               varTotal1 = 0.0_dp
               varTotal2 = 0.0_dp
               do u_j = u_windowStart, u_i
                  u_tempReal = inReal(u_j) - shift
                  varTotal1 = varTotal1 + u_tempReal
                  u_tempReal = u_tempReal * u_tempReal
                  varTotal2 = varTotal2 + u_tempReal
               end do
               meanValue1 = varTotal1 * u_invPeriod
               variance = (varTotal2 * u_invPeriod) - (meanValue1 * meanValue1)
               if (variance < (0.000001_dp * (varTotal2 * u_invPeriod))) then
                  shift = inReal(u_i)
                  varTotal1 = 0.0_dp
                  varTotal2 = 0.0_dp
                  do u_j = u_windowStart, u_i
                     u_tempReal = inReal(u_j) - shift
                     varTotal1 = varTotal1 + u_tempReal
                     u_tempReal = u_tempReal * u_tempReal
                     varTotal2 = varTotal2 + u_tempReal
                  end do
                  meanValue1 = varTotal1 * u_invPeriod
                  variance = (varTotal2 * u_invPeriod) - (meanValue1 * meanValue1)
               end if
               u_peakTotal2 = varTotal2
               if (variance < (0.000000000001_dp * (varTotal2 * u_invPeriod))) then
                  variance = 0.0_dp
               end if
               u_tempReal = inReal(u_windowStart) - shift
               varTotal1 = varTotal1 - u_tempReal
               u_tempReal = u_tempReal * u_tempReal
               varTotal2 = varTotal2 - u_tempReal
            end if
            outReal(u_outIdx) = variance
            u_outIdx = u_outIdx + 1
            u_i = u_i + 1
            if (.not. (u_i <= u_tileEnd)) exit
         end do
         if (optInNbDevUp == optInNbDevDn) then
            do u_k = 0, (u_outIdx - u_tileBase) - 1
               middle = u_mid(u_k)
               tempReal = sqrt(outReal((u_tileBase + u_k))) * optInNbDevUp
               upper = middle + tempReal
               lower = middle - tempReal
               den = upper - lower
               outReal((u_tileBase + u_k)) = (u_x(u_k) - lower) / den
               if (den == 0.0_dp) then
                  outReal((u_tileBase + u_k)) = 0.5_dp
               end if
            end do
         else
            do u_k = 0, (u_outIdx - u_tileBase) - 1
               middle = u_mid(u_k)
               deviation = sqrt(outReal((u_tileBase + u_k)))
               upper = ieee_fma(deviation, optInNbDevUp, middle)
               lower = middle - (deviation * optInNbDevDn)
               den = upper - lower
               outReal((u_tileBase + u_k)) = (u_x(u_k) - lower) / den
               if (den == 0.0_dp) then
                  outReal((u_tileBase + u_k)) = 0.5_dp
               end if
            end do
         end if
         if (.not. (u_i <= endIdx)) exit
      end do
      outNBElement = u_outIdx
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
   if (TA_PERCENTB_Lookback(optInTimePeriod, optInNbDevUp, optInNbDevDn, optInMAType) > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (allocated(tempMA)) deallocate (tempMA)
   allocate (tempMA(0:((endIdx - startIdx) + 1) - 1))
   if (.not. allocated(tempMA)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   retCode = TA_MA(startIdx, endIdx, inReal, optInTimePeriod, optInMAType, maBegIdx, maNbElement, tempMA)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempMA)) deallocate (tempMA)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_VAR(maBegIdx, endIdx, inReal, optInTimePeriod, 1.0_dp, outBegIdx, outNBElement, outReal)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempMA)) deallocate (tempMA)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   xBegIdx = outBegIdx
   offsetMA = maNbElement - outNBElement
   if (optInNbDevUp == optInNbDevDn) then
      do i = 0, outNBElement - 1
         middle = tempMA((i + offsetMA))
         tempReal = sqrt(outReal(i)) * optInNbDevUp
         upper = middle + tempReal
         lower = middle - tempReal
         den = upper - lower
         outReal(i) = (inReal((xBegIdx + i)) - lower) / den
         if (den == 0.0_dp) then
            outReal(i) = 0.5_dp
         end if
      end do
   else
      do i = 0, outNBElement - 1
         middle = tempMA((i + offsetMA))
         deviation = sqrt(outReal(i))
         upper = ieee_fma(deviation, optInNbDevUp, middle)
         lower = middle - (deviation * optInNbDevDn)
         den = upper - lower
         outReal(i) = (inReal((xBegIdx + i)) - lower) / den
         if (den == 0.0_dp) then
            outReal(i) = 0.5_dp
         end if
      end do
   end if
   if (allocated(tempMA)) deallocate (tempMA)
   ta_ret = TA_SUCCESS
   return
end function TA_PERCENTB

end module ta_func_percentb
