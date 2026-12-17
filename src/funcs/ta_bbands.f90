!> Bollinger Bands (Overlap Studies): TA-Lib's TA_BBANDS,
!> translated from its C source (src/ta_func/ta_BBANDS.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_bbands
use ta_common
use ta_defs
use ta_func_ma
use ta_func_stddev
implicit none
private
public :: TA_BBANDS_Lookback, TA_BBANDS

contains

integer function TA_BBANDS_Lookback(optInTimePeriod, optInNbDevUp, optInNbDevDn, optInMAType) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInNbDevUp
   real(dp), value :: optInNbDevDn
   integer, value :: optInMAType
   integer :: maLookback
   integer :: stddevLookback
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
   maLookback = TA_MA_Lookback(optInTimePeriod, optInMAType)
   stddevLookback = TA_STDDEV_Lookback(optInTimePeriod, 1.0_dp)
   ta_ret = merge(maLookback, stddevLookback, (maLookback > stddevLookback))
   return
end function TA_BBANDS_Lookback

integer function TA_BBANDS(startIdx, endIdx, inReal, optInTimePeriod, optInNbDevUp, optInNbDevDn, optInMAType, outBegIdx,  &
   outNBElement, outRealUpperBand, outRealMiddleBand, outRealLowerBand) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInNbDevUp
   real(dp), value :: optInNbDevDn
   integer, value :: optInMAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outRealUpperBand(0:)
   real(dp), intent(inout) :: outRealMiddleBand(0:)
   real(dp), intent(inout) :: outRealLowerBand(0:)
   integer :: retCode
   integer :: i
   integer :: maBegIdx
   integer :: shiftIdx
   real(dp) :: tempReal
   real(dp) :: tempReal2
   real(dp), allocatable :: tempBuffer1(:)
   real(dp), allocatable :: tempBuffer2(:)
   real(dp) :: maTotal
   real(dp) :: shift
   real(dp) :: varTotal1
   real(dp) :: varTotal2
   real(dp) :: meanValue1
   real(dp) :: u_meanValue2
   real(dp) :: variance
   real(dp) :: u_invPeriod
   real(dp) :: u_tempReal
   real(dp) :: u_peakMeanValue2
   integer :: u_i
   integer :: u_j
   integer :: u_outIdx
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
      tempBuffer1 = outRealMiddleBand
      tempBuffer2 = outRealUpperBand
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
      u_peakMeanValue2 = varTotal2 * u_invPeriod
      do
         maTotal = maTotal + inReal(u_i)
         u_tempReal = inReal(u_i) - shift
         varTotal1 = varTotal1 + u_tempReal
         u_tempReal = u_tempReal * u_tempReal
         varTotal2 = varTotal2 + u_tempReal
         u_meanValue2 = varTotal2 * u_invPeriod
         u_peakMeanValue2 = merge(u_meanValue2, u_peakMeanValue2, (u_meanValue2 > u_peakMeanValue2))
         meanValue1 = varTotal1 * u_invPeriod
         variance = u_meanValue2 - (meanValue1 * meanValue1)
         tempBuffer1(u_outIdx) = maTotal
         maTotal = maTotal - inReal(u_trailingIdx)
         u_tempReal = inReal(u_trailingIdx) - shift
         varTotal1 = varTotal1 - u_tempReal
         u_tempReal = u_tempReal * u_tempReal
         varTotal2 = varTotal2 - u_tempReal
         u_trailingIdx = u_trailingIdx + 1
         u_barsSinceReseed = u_barsSinceReseed - 1
         if ((variance < (0.000001_dp * u_peakMeanValue2)) .or. (u_barsSinceReseed <= 0)) then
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
            u_peakMeanValue2 = varTotal2 * u_invPeriod
            if (variance < (0.000000000001_dp * (varTotal2 * u_invPeriod))) then
               variance = 0.0_dp
            end if
            u_tempReal = inReal(u_windowStart) - shift
            varTotal1 = varTotal1 - u_tempReal
            u_tempReal = u_tempReal * u_tempReal
            varTotal2 = varTotal2 - u_tempReal
         end if
         tempBuffer2(u_outIdx) = variance
         u_outIdx = u_outIdx + 1
         u_i = u_i + 1
         if (.not. (u_i <= endIdx)) exit
      end do
      outNBElement = u_outIdx
      outBegIdx = startIdx
      if (optInNbDevUp == optInNbDevDn) then
         do i = 0, outNBElement - 1
            tempReal2 = tempBuffer1(i) / optInTimePeriod
            tempReal = tempBuffer2(i)
            tempReal = merge(sqrt(tempReal), 0.0_dp, (tempReal /= 0.0_dp))
            tempReal = tempReal * optInNbDevUp
            outRealMiddleBand(i) = tempReal2
            outRealUpperBand(i) = tempReal2 + tempReal
            outRealLowerBand(i) = tempReal2 - tempReal
         end do
      else
         do i = 0, outNBElement - 1
            tempReal2 = tempBuffer1(i) / optInTimePeriod
            tempReal = tempBuffer2(i)
            tempReal = merge(sqrt(tempReal), 0.0_dp, (tempReal /= 0.0_dp))
            outRealMiddleBand(i) = tempReal2
            outRealUpperBand(i) = ieee_fma(tempReal, optInNbDevUp, tempReal2)
            outRealLowerBand(i) = tempReal2 - (tempReal * optInNbDevDn)
         end do
      end if
      ta_ret = TA_SUCCESS
      return
   end if
   if (TA_BBANDS_Lookback(optInTimePeriod, optInNbDevUp, optInNbDevDn, optInMAType) > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if ((startIdx >= TA_STDDEV_Lookback(optInTimePeriod, 1.0_dp)) .or. (TA_MA_Lookback(optInTimePeriod, optInMAType) >=  &
      TA_STDDEV_Lookback(optInTimePeriod, 1.0_dp))) then
      retCode = TA_MA(startIdx, endIdx, inReal, optInTimePeriod, optInMAType, outBegIdx, outNBElement, outRealMiddleBand)
      if ((retCode /= TA_SUCCESS) .or. (outNBElement == 0)) then
         outNBElement = 0
         ta_ret = retCode
         return
      end if
      retCode = TA_STDDEV(outBegIdx, endIdx, inReal, optInTimePeriod, 1.0_dp, outBegIdx, outNBElement, outRealUpperBand)
      if (retCode /= TA_SUCCESS) then
         outNBElement = 0
         ta_ret = retCode
         return
      end if
      if (optInNbDevUp == optInNbDevDn) then
         do i = 0, outNBElement - 1
            tempReal = outRealUpperBand(i) * optInNbDevUp
            tempReal2 = outRealMiddleBand(i)
            outRealUpperBand(i) = tempReal2 + tempReal
            outRealLowerBand(i) = tempReal2 - tempReal
         end do
      else
         do i = 0, outNBElement - 1
            tempReal = outRealUpperBand(i)
            tempReal2 = outRealMiddleBand(i)
            outRealUpperBand(i) = ieee_fma(tempReal, optInNbDevUp, tempReal2)
            outRealLowerBand(i) = tempReal2 - (tempReal * optInNbDevDn)
         end do
      end if
      ta_ret = TA_SUCCESS
      return
   end if
   if (allocated(tempBuffer1)) deallocate (tempBuffer1)
   allocate (tempBuffer1(0:((endIdx - startIdx) + 1) - 1))
   if (.not. allocated(tempBuffer1)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   retCode = TA_MA(startIdx, endIdx, inReal, optInTimePeriod, optInMAType, outBegIdx, outNBElement, tempBuffer1)
   if ((retCode /= TA_SUCCESS) .or. (outNBElement == 0)) then
      outNBElement = 0
      if (allocated(tempBuffer1)) deallocate (tempBuffer1)
      ta_ret = retCode
      return
   end if
   maBegIdx = outBegIdx
   retCode = TA_STDDEV(outBegIdx, endIdx, inReal, optInTimePeriod, 1.0_dp, outBegIdx, outNBElement, outRealUpperBand)
   if (retCode /= TA_SUCCESS) then
      outNBElement = 0
      if (allocated(tempBuffer1)) deallocate (tempBuffer1)
      ta_ret = retCode
      return
   end if
   if (outBegIdx > maBegIdx) then
      shiftIdx = outBegIdx - maBegIdx
   else
      shiftIdx = 0
   end if
   outRealMiddleBand(0:0 + outNBElement - 1) = tempBuffer1(shiftIdx:shiftIdx + outNBElement - 1)
   if (optInNbDevUp == optInNbDevDn) then
      do i = 0, outNBElement - 1
         tempReal = outRealUpperBand(i) * optInNbDevUp
         tempReal2 = outRealMiddleBand(i)
         outRealUpperBand(i) = tempReal2 + tempReal
         outRealLowerBand(i) = tempReal2 - tempReal
      end do
   else
      do i = 0, outNBElement - 1
         tempReal = outRealUpperBand(i)
         tempReal2 = outRealMiddleBand(i)
         outRealUpperBand(i) = ieee_fma(tempReal, optInNbDevUp, tempReal2)
         outRealLowerBand(i) = tempReal2 - (tempReal * optInNbDevDn)
      end do
   end if
   if (allocated(tempBuffer1)) deallocate (tempBuffer1)
   ta_ret = TA_SUCCESS
   return
end function TA_BBANDS

end module ta_func_bbands
