!> Hilbert Transform - Trend vs Cycle Mode (Cycle Indicators): TA-Lib's TA_HT_TRENDMODE,
!> translated from its C source (src/ta_func/ta_HT_TRENDMODE.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_ht_trendmode
use ta_common
use ta_defs
implicit none
private
public :: TA_HT_TRENDMODE_Lookback, TA_HT_TRENDMODE

contains

integer function TA_HT_TRENDMODE_Lookback() result(ta_ret)
   ta_ret = 0
   ta_ret = 63 + merge(TA_Globals%unstablePeriod(TA_FUNC_UNST_HT_TRENDMODE), merge((120 + (20 * 4)), (120 + (20 * 8)),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_HT_TRENDMODE) == (100000000 + 4))),  &
      (TA_Globals%unstablePeriod(TA_FUNC_UNST_HT_TRENDMODE) <= 100000000))
   return
end function TA_HT_TRENDMODE_Lookback

integer function TA_HT_TRENDMODE(startIdx, endIdx, inReal, outBegIdx, outNBElement, outInteger) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   integer, intent(inout) :: outInteger(0:)
   integer :: outIdx
   integer :: i
   integer :: j
   integer :: lookbackTotal
   integer :: today
   real(dp) :: tempReal
   real(dp) :: tempReal2
   real(dp) :: adjustedPrevPeriod
   real(dp) :: period
   integer :: trailingWMAIdx
   real(dp) :: periodWMASum
   real(dp) :: periodWMASub
   real(dp) :: trailingWMAValue
   real(dp) :: smoothedValue
   real(dp) :: iTrend1
   real(dp) :: iTrend2
   real(dp) :: iTrend3
   real(dp) :: a
   real(dp) :: b
   real(dp) :: hilbertTempReal
   integer :: hilbertIdx
   real(dp) :: detrender_Odd(0:3 - 1)
   real(dp) :: detrender_Even(0:3 - 1)
   real(dp) :: detrender
   real(dp) :: prev_detrender_Odd
   real(dp) :: prev_detrender_Even
   real(dp) :: prev_detrender_input_Odd
   real(dp) :: prev_detrender_input_Even
   real(dp) :: Q1_Odd(0:3 - 1)
   real(dp) :: Q1_Even(0:3 - 1)
   real(dp) :: Q1
   real(dp) :: prev_Q1_Odd
   real(dp) :: prev_Q1_Even
   real(dp) :: prev_Q1_input_Odd
   real(dp) :: prev_Q1_input_Even
   real(dp) :: jI_Odd(0:3 - 1)
   real(dp) :: jI_Even(0:3 - 1)
   real(dp) :: jI
   real(dp) :: prev_jI_Odd
   real(dp) :: prev_jI_Even
   real(dp) :: prev_jI_input_Odd
   real(dp) :: prev_jI_input_Even
   real(dp) :: jQ_Odd(0:3 - 1)
   real(dp) :: jQ_Even(0:3 - 1)
   real(dp) :: jQ
   real(dp) :: prev_jQ_Odd
   real(dp) :: prev_jQ_Even
   real(dp) :: prev_jQ_input_Odd
   real(dp) :: prev_jQ_input_Even
   real(dp) :: Q2
   real(dp) :: I2
   real(dp) :: prevQ2
   real(dp) :: prevI2
   real(dp) :: Re
   real(dp) :: Im
   real(dp) :: I1ForOddPrev2
   real(dp) :: I1ForOddPrev3
   real(dp) :: I1ForEvenPrev2
   real(dp) :: I1ForEvenPrev3
   real(dp) :: rad2Deg
   real(dp) :: deg2Rad
   real(dp) :: constDeg2RadBy360
   real(dp) :: todayValue
   real(dp) :: smoothPeriod
   real(dp) :: local_smoothPrice(0:50 - 1)
   real(dp), allocatable :: smoothPrice(:)
   integer :: smoothPrice_Idx
   integer :: maxIdx_smoothPrice
   integer :: idx
   integer :: DCPeriodInt
   real(dp) :: DCPhase
   real(dp) :: DCPeriod
   real(dp) :: imagPart
   real(dp) :: realPart
   integer :: daysInTrend
   integer :: trend
   real(dp) :: prevDCPhase
   real(dp) :: trendline
   real(dp) :: prevSine
   real(dp) :: prevLeadSine
   real(dp) :: sine
   real(dp) :: leadSine
   logical :: ta_cond
   ta_ret = 0
   if (allocated(smoothPrice)) deallocate (smoothPrice)
   allocate (smoothPrice(0:(50) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   a = 0.0962_dp
   b = 0.5769_dp
   if (allocated(smoothPrice)) deallocate (smoothPrice)
   allocate (smoothPrice(0:(50) - 1))
   maxIdx_smoothPrice = ((50)) - 1
   smoothPrice_Idx = 0
   iTrend3 = 0.0_dp
   iTrend2 = iTrend3
   iTrend1 = iTrend2
   daysInTrend = 0
   DCPhase = 0.0_dp
   prevDCPhase = DCPhase
   sine = 0.0_dp
   prevSine = sine
   leadSine = 0.0_dp
   prevLeadSine = leadSine
   tempReal = atan(real(1, dp))
   rad2Deg = 45.0_dp / tempReal
   deg2Rad = 1.0_dp / rad2Deg
   constDeg2RadBy360 = tempReal * 8.0_dp
   lookbackTotal = TA_HT_TRENDMODE_Lookback()
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   outBegIdx = startIdx
   trailingWMAIdx = startIdx - lookbackTotal
   today = trailingWMAIdx
   tempReal = inReal(today)
   today = today + 1
   periodWMASub = tempReal
   periodWMASum = tempReal
   tempReal = inReal(today)
   today = today + 1
   periodWMASub = periodWMASub + tempReal
   periodWMASum = periodWMASum + (tempReal * 2.0_dp)
   tempReal = inReal(today)
   today = today + 1
   periodWMASub = periodWMASub + tempReal
   periodWMASum = periodWMASum + (tempReal * 3.0_dp)
   trailingWMAValue = 0.0_dp
   i = 34
   do
      tempReal = inReal(today)
      today = today + 1
      periodWMASub = periodWMASub + tempReal
      periodWMASub = periodWMASub - trailingWMAValue
      periodWMASum = periodWMASum + (tempReal * 4.0_dp)
      trailingWMAValue = inReal(trailingWMAIdx)
      trailingWMAIdx = trailingWMAIdx + 1
      smoothedValue = periodWMASum * 0.1_dp
      periodWMASum = periodWMASum - periodWMASub
      i = i - 1
      ta_cond = i /= 0
      if (.not. ta_cond) exit
   end do
   hilbertIdx = 0
   detrender_Odd(0) = 0.0_dp
   detrender_Odd(1) = 0.0_dp
   detrender_Odd(2) = 0.0_dp
   detrender_Even(0) = 0.0_dp
   detrender_Even(1) = 0.0_dp
   detrender_Even(2) = 0.0_dp
   detrender = 0.0_dp
   prev_detrender_Odd = 0.0_dp
   prev_detrender_Even = 0.0_dp
   prev_detrender_input_Odd = 0.0_dp
   prev_detrender_input_Even = 0.0_dp
   Q1_Odd(0) = 0.0_dp
   Q1_Odd(1) = 0.0_dp
   Q1_Odd(2) = 0.0_dp
   Q1_Even(0) = 0.0_dp
   Q1_Even(1) = 0.0_dp
   Q1_Even(2) = 0.0_dp
   Q1 = 0.0_dp
   prev_Q1_Odd = 0.0_dp
   prev_Q1_Even = 0.0_dp
   prev_Q1_input_Odd = 0.0_dp
   prev_Q1_input_Even = 0.0_dp
   jI_Odd(0) = 0.0_dp
   jI_Odd(1) = 0.0_dp
   jI_Odd(2) = 0.0_dp
   jI_Even(0) = 0.0_dp
   jI_Even(1) = 0.0_dp
   jI_Even(2) = 0.0_dp
   jI = 0.0_dp
   prev_jI_Odd = 0.0_dp
   prev_jI_Even = 0.0_dp
   prev_jI_input_Odd = 0.0_dp
   prev_jI_input_Even = 0.0_dp
   jQ_Odd(0) = 0.0_dp
   jQ_Odd(1) = 0.0_dp
   jQ_Odd(2) = 0.0_dp
   jQ_Even(0) = 0.0_dp
   jQ_Even(1) = 0.0_dp
   jQ_Even(2) = 0.0_dp
   jQ = 0.0_dp
   prev_jQ_Odd = 0.0_dp
   prev_jQ_Even = 0.0_dp
   prev_jQ_input_Odd = 0.0_dp
   prev_jQ_input_Even = 0.0_dp
   period = 0.0_dp
   outIdx = 0
   prevQ2 = 0.0_dp
   prevI2 = prevQ2
   Im = 0.0_dp
   Re = Im
   I1ForEvenPrev3 = 0.0_dp
   I1ForOddPrev3 = I1ForEvenPrev3
   I1ForEvenPrev2 = 0.0_dp
   I1ForOddPrev2 = I1ForEvenPrev2
   smoothPeriod = 0.0_dp
   do i = 0, 50 - 1
      smoothPrice(i) = 0.0_dp
   end do
   DCPhase = 0.0_dp
   do while (today <= endIdx)
      adjustedPrevPeriod = ieee_fma(0.075_dp, period, 0.54_dp)
      todayValue = inReal(today)
      periodWMASub = periodWMASub + todayValue
      periodWMASub = periodWMASub - trailingWMAValue
      periodWMASum = periodWMASum + (todayValue * 4.0_dp)
      trailingWMAValue = inReal(trailingWMAIdx)
      trailingWMAIdx = trailingWMAIdx + 1
      smoothedValue = periodWMASum * 0.1_dp
      periodWMASum = periodWMASum - periodWMASub
      smoothPrice(smoothPrice_Idx) = smoothedValue
      if (mod(today, 2) == 0) then
         hilbertTempReal = a * smoothedValue
         detrender = -detrender_Even(hilbertIdx)
         detrender_Even(hilbertIdx) = hilbertTempReal
         detrender = detrender + hilbertTempReal
         detrender = detrender - prev_detrender_Even
         prev_detrender_Even = b * prev_detrender_input_Even
         detrender = detrender + prev_detrender_Even
         prev_detrender_input_Even = smoothedValue
         detrender = detrender * adjustedPrevPeriod
         hilbertTempReal = a * detrender
         Q1 = -Q1_Even(hilbertIdx)
         Q1_Even(hilbertIdx) = hilbertTempReal
         Q1 = Q1 + hilbertTempReal
         Q1 = Q1 - prev_Q1_Even
         prev_Q1_Even = b * prev_Q1_input_Even
         Q1 = Q1 + prev_Q1_Even
         prev_Q1_input_Even = detrender
         Q1 = Q1 * adjustedPrevPeriod
         hilbertTempReal = a * I1ForEvenPrev3
         jI = -jI_Even(hilbertIdx)
         jI_Even(hilbertIdx) = hilbertTempReal
         jI = jI + hilbertTempReal
         jI = jI - prev_jI_Even
         prev_jI_Even = b * prev_jI_input_Even
         jI = jI + prev_jI_Even
         prev_jI_input_Even = I1ForEvenPrev3
         jI = jI * adjustedPrevPeriod
         hilbertTempReal = a * Q1
         jQ = -jQ_Even(hilbertIdx)
         jQ_Even(hilbertIdx) = hilbertTempReal
         jQ = jQ + hilbertTempReal
         jQ = jQ - prev_jQ_Even
         prev_jQ_Even = b * prev_jQ_input_Even
         jQ = jQ + prev_jQ_Even
         prev_jQ_input_Even = Q1
         jQ = jQ * adjustedPrevPeriod
         hilbertIdx = hilbertIdx + 1
         ta_cond = hilbertIdx == 3
         if (ta_cond) then
            hilbertIdx = 0
         end if
         Q2 = ieee_fma(0.2_dp, (Q1 + jI), (0.8_dp * prevQ2))
         I2 = ieee_fma(0.2_dp, (I1ForEvenPrev3 - jQ), (0.8_dp * prevI2))
         I1ForOddPrev3 = I1ForOddPrev2
         I1ForOddPrev2 = detrender
      else
         hilbertTempReal = a * smoothedValue
         detrender = -detrender_Odd(hilbertIdx)
         detrender_Odd(hilbertIdx) = hilbertTempReal
         detrender = detrender + hilbertTempReal
         detrender = detrender - prev_detrender_Odd
         prev_detrender_Odd = b * prev_detrender_input_Odd
         detrender = detrender + prev_detrender_Odd
         prev_detrender_input_Odd = smoothedValue
         detrender = detrender * adjustedPrevPeriod
         hilbertTempReal = a * detrender
         Q1 = -Q1_Odd(hilbertIdx)
         Q1_Odd(hilbertIdx) = hilbertTempReal
         Q1 = Q1 + hilbertTempReal
         Q1 = Q1 - prev_Q1_Odd
         prev_Q1_Odd = b * prev_Q1_input_Odd
         Q1 = Q1 + prev_Q1_Odd
         prev_Q1_input_Odd = detrender
         Q1 = Q1 * adjustedPrevPeriod
         hilbertTempReal = a * I1ForOddPrev3
         jI = -jI_Odd(hilbertIdx)
         jI_Odd(hilbertIdx) = hilbertTempReal
         jI = jI + hilbertTempReal
         jI = jI - prev_jI_Odd
         prev_jI_Odd = b * prev_jI_input_Odd
         jI = jI + prev_jI_Odd
         prev_jI_input_Odd = I1ForOddPrev3
         jI = jI * adjustedPrevPeriod
         hilbertTempReal = a * Q1
         jQ = -jQ_Odd(hilbertIdx)
         jQ_Odd(hilbertIdx) = hilbertTempReal
         jQ = jQ + hilbertTempReal
         jQ = jQ - prev_jQ_Odd
         prev_jQ_Odd = b * prev_jQ_input_Odd
         jQ = jQ + prev_jQ_Odd
         prev_jQ_input_Odd = Q1
         jQ = jQ * adjustedPrevPeriod
         Q2 = ieee_fma(0.2_dp, (Q1 + jI), (0.8_dp * prevQ2))
         I2 = ieee_fma(0.2_dp, (I1ForOddPrev3 - jQ), (0.8_dp * prevI2))
         I1ForEvenPrev3 = I1ForEvenPrev2
         I1ForEvenPrev2 = detrender
      end if
      Re = ieee_fma(0.8_dp, Re, (0.2_dp * ieee_fma(I2, prevI2, (Q2 * prevQ2))))
      Im = ieee_fma(0.8_dp, Im, (0.2_dp * ((I2 * prevQ2) - (Q2 * prevI2))))
      prevQ2 = Q2
      prevI2 = I2
      tempReal = period
      if ((Im /= 0.0_dp) .and. (Re /= 0.0_dp)) then
         period = 360.0_dp / (atan((Im / Re)) * rad2Deg)
      end if
      tempReal2 = 1.5_dp * tempReal
      if (period > tempReal2) then
         period = tempReal2
      end if
      tempReal2 = 0.67_dp * tempReal
      if (period < tempReal2) then
         period = tempReal2
      end if
      if (period < 6) then
         period = 6
      else if (period > 50) then
         period = 50
      end if
      period = ieee_fma(0.2_dp, period, (0.8_dp * tempReal))
      smoothPeriod = ieee_fma(0.67_dp, smoothPeriod, (0.33_dp * period))
      prevDCPhase = DCPhase
      DCPeriod = smoothPeriod + 0.5_dp
      if (DCPeriod >= 0.0_dp) then
         DCPeriodInt = int(DCPeriod)
      else
         DCPeriodInt = 0
      end if
      realPart = 0.0_dp
      imagPart = 0.0_dp
      idx = smoothPrice_Idx
      do i = 0, DCPeriodInt - 1
         tempReal = (real(i, dp) * constDeg2RadBy360) / real(DCPeriodInt, dp)
         tempReal2 = smoothPrice(idx)
         realPart = realPart + (sin(tempReal) * tempReal2)
         imagPart = imagPart + (cos(tempReal) * tempReal2)
         if (idx == 0) then
            idx = 50 - 1
         else
            idx = idx - 1
         end if
      end do
      tempReal = abs(imagPart)
      if (tempReal > 0.0_dp) then
         DCPhase = atan((realPart / imagPart)) * rad2Deg
      else if (tempReal <= 0.01_dp) then
         if (realPart < 0.0_dp) then
            DCPhase = DCPhase - 90.0_dp
         else if (realPart > 0.0_dp) then
            DCPhase = DCPhase + 90.0_dp
         end if
      end if
      DCPhase = DCPhase + 90.0_dp
      DCPhase = DCPhase + (360.0_dp / smoothPeriod)
      if (imagPart < 0.0_dp) then
         DCPhase = DCPhase + 180.0_dp
      end if
      if (DCPhase > 315.0_dp) then
         DCPhase = DCPhase - 360.0_dp
      end if
      prevSine = sine
      prevLeadSine = leadSine
      sine = sin((DCPhase * deg2Rad))
      leadSine = sin(((DCPhase + 45) * deg2Rad))
      DCPeriod = smoothPeriod + 0.5_dp
      if (DCPeriod >= 0.0_dp) then
         DCPeriodInt = int(DCPeriod)
      else
         DCPeriodInt = 0
      end if
      tempReal = 0.0_dp
      do j = 0, 50 - 1
         if (j < DCPeriodInt) then
            tempReal = tempReal + inReal((today - j))
         end if
      end do
      if (DCPeriodInt > 0) then
         tempReal = tempReal / real(DCPeriodInt, dp)
      end if
      trendline = (ieee_fma(2.0_dp, iTrend2, ieee_fma(4.0_dp, tempReal, (3.0_dp * iTrend1))) + iTrend3) / 10.0_dp
      iTrend3 = iTrend2
      iTrend2 = iTrend1
      iTrend1 = tempReal
      trend = 1
      if (((sine > leadSine) .and. (prevSine <= prevLeadSine)) .or. ((sine < leadSine) .and. (prevSine >= prevLeadSine))) then
         daysInTrend = 0
         trend = 0
      end if
      daysInTrend = daysInTrend + 1
      if (daysInTrend < (0.5_dp * smoothPeriod)) then
         trend = 0
      end if
      tempReal = DCPhase - prevDCPhase
      if ((smoothPeriod /= 0.0_dp) .and. ((tempReal > ((0.67_dp * 360.0_dp) / smoothPeriod)) .and. (tempReal < ((1.5_dp *  &
         360.0_dp) / smoothPeriod)))) then
         trend = 0
      end if
      tempReal = smoothPrice(smoothPrice_Idx)
      if ((trendline /= 0.0_dp) .and. (abs(((tempReal - trendline) / trendline)) >= 0.015_dp)) then
         trend = 1
      end if
      if (today >= startIdx) then
         outInteger(outIdx) = trend
         outIdx = outIdx + 1
      end if
      smoothPrice_Idx = smoothPrice_Idx + 1
      if (smoothPrice_Idx > maxIdx_smoothPrice) then
         smoothPrice_Idx = 0
      end if
      today = today + 1
   end do
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_HT_TRENDMODE

end module ta_func_ht_trendmode
