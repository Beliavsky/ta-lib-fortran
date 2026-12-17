!> Vortex Indicator (Momentum Indicators): TA-Lib's TA_VORTEX,
!> translated from its C source (src/ta_func/ta_VORTEX.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_vortex
use ta_common
use ta_defs
implicit none
private
public :: TA_VORTEX_Lookback, TA_VORTEX

contains

integer function TA_VORTEX_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 14
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_VORTEX_Lookback

integer function TA_VORTEX(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, outBegIdx, outNBElement, outPlusVI,  &
   outMinusVI) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outPlusVI(0:)
   real(dp), intent(inout) :: outMinusVI(0:)
   integer :: outIdx
   integer :: today
   integer :: trailingIdx
   integer :: lookbackTotal
   integer :: i
   integer :: nullRun
   integer :: live
   integer :: seeded
   real(dp) :: prevHigh
   real(dp) :: prevLow
   real(dp) :: prevClose
   real(dp) :: sTR
   real(dp) :: sVMM
   real(dp) :: sVMP
   real(dp) :: curTR
   real(dp) :: curVMP
   real(dp) :: curVMM
   real(dp) :: trueRange
   real(dp) :: tempDouble
   real(dp) :: tempLT
   real(dp) :: tempHT
   real(dp) :: tempCY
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
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_VORTEX_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   sTR = 0.0_dp
   sVMP = 0.0_dp
   sVMM = 0.0_dp
   nullRun = 0
   do i = ((startIdx - optInTimePeriod) + 1), startIdx - 1
      tempLT = inLow(i)
      tempHT = inHigh(i)
      tempCY = inClose((i - 1))
      trueRange = tempHT - tempLT
      tempDouble = abs((tempCY - tempHT))
      if (tempDouble > trueRange) then
         trueRange = tempDouble
      end if
      tempDouble = abs((tempCY - tempLT))
      if (tempDouble > trueRange) then
         trueRange = tempDouble
      end if
      sTR = sTR + trueRange
      sVMP = sVMP + abs((inHigh(i) - inLow((i - 1))))
      sVMM = sVMM + abs((inLow(i) - inHigh((i - 1))))
      live = merge(0, 1, (trueRange <= 0.0_dp))
      nullRun = iand((nullRun + 1), (live - 1))
   end do
   outIdx = 0
   today = startIdx
   trailingIdx = (startIdx - optInTimePeriod) + 1
   do while (today <= endIdx)
      tempLT = inLow(today)
      tempHT = inHigh(today)
      tempCY = inClose((today - 1))
      trueRange = tempHT - tempLT
      tempDouble = abs((tempCY - tempHT))
      if (tempDouble > trueRange) then
         trueRange = tempDouble
      end if
      tempDouble = abs((tempCY - tempLT))
      if (tempDouble > trueRange) then
         trueRange = tempDouble
      end if
      sTR = sTR + trueRange
      sVMP = sVMP + abs((inHigh(today) - inLow((today - 1))))
      sVMM = sVMM + abs((inLow(today) - inHigh((today - 1))))
      live = merge(0, 1, (trueRange <= 0.0_dp))
      nullRun = iand((nullRun + 1), (live - 1))
      if (.not. (.not. (nullRun >= optInTimePeriod))) then
         nullRun = optInTimePeriod
         sTR = 0.0_dp
      end if
      curTR = sTR
      curVMP = sVMP
      curVMM = sVMM
      tempLT = inLow(trailingIdx)
      tempHT = inHigh(trailingIdx)
      tempCY = inClose((trailingIdx - 1))
      trueRange = tempHT - tempLT
      tempDouble = abs((tempCY - tempHT))
      if (tempDouble > trueRange) then
         trueRange = tempDouble
      end if
      tempDouble = abs((tempCY - tempLT))
      if (tempDouble > trueRange) then
         trueRange = tempDouble
      end if
      sTR = sTR - trueRange
      sVMP = sVMP - abs((inHigh(trailingIdx) - inLow((trailingIdx - 1))))
      sVMM = sVMM - abs((inLow(trailingIdx) - inHigh((trailingIdx - 1))))
      trailingIdx = trailingIdx + 1
      if (curTR > 0.0_dp) then
         outPlusVI(outIdx) = curVMP / curTR
         outMinusVI(outIdx) = curVMM / curTR
      else
         outPlusVI(outIdx) = 0.0_dp
         outMinusVI(outIdx) = 0.0_dp
      end if
      if (.not. (.not. ((sVMP < 0.0_dp) .or. (sVMM < 0.0_dp)))) then
         sTR = 0.0_dp
         sVMP = 0.0_dp
         sVMM = 0.0_dp
         seeded = 0
         do i = (today - optInTimePeriod), today
            if (seeded > 1) then
               tempLT = inLow(i)
               tempHT = inHigh(i)
               trueRange = tempHT - tempLT
               tempDouble = abs((prevClose - tempHT))
               if (tempDouble > trueRange) then
                  trueRange = tempDouble
               end if
               tempDouble = abs((prevClose - tempLT))
               if (tempDouble > trueRange) then
                  trueRange = tempDouble
               end if
               sTR = sTR + trueRange
               sVMP = sVMP + abs((tempHT - prevLow))
               sVMM = sVMM + abs((tempLT - prevHigh))
            end if
            prevHigh = inHigh(i)
            prevLow = inLow(i)
            prevClose = inClose(i)
            seeded = seeded + 1
         end do
      end if
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_VORTEX

end module ta_func_vortex
