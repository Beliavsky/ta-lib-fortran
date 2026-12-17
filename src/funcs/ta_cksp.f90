!> Chande Kroll Stop (Overlap Studies): TA-Lib's TA_CKSP,
!> translated from its C source (src/ta_func/ta_CKSP.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cksp
use ta_common
use ta_defs
use ta_func_atr
implicit none
private
public :: TA_CKSP_Lookback, TA_CKSP

contains

integer function cksp_auto_offset(optInTimePeriod, optInMultiplier, optInStopPeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInMultiplier
   integer, value :: optInStopPeriod
   ta_ret = 0
   ta_ret = merge(0, merge((optInStopPeriod - 1), (optInStopPeriod - 1), (TA_Globals%unstablePeriod(TA_FUNC_UNST_ATR) ==  &
      (100000000 + 4))), (TA_Globals%unstablePeriod(TA_FUNC_UNST_ATR) <= 100000000))
   return
end function cksp_auto_offset

integer function TA_CKSP_Lookback(optInTimePeriod, optInMultiplier, optInStopPeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInMultiplier
   integer, value :: optInStopPeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInMultiplier == (-4e+37_dp)) then
      optInMultiplier = 1
   else if (.not. ((optInMultiplier >= 0e0_dp) .and. (optInMultiplier <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInStopPeriod == TA_INTEGER_DEFAULT) then
      optInStopPeriod = 9
   else if ((optInStopPeriod < 1) .or. (optInStopPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = ((TA_ATR_Lookback(optInTimePeriod) + optInStopPeriod) - 1) + merge(0, cksp_auto_offset(optInTimePeriod,  &
      optInMultiplier, optInStopPeriod), (TA_Globals%unstablePeriod(TA_FUNC_UNST_ATR) <= 100000000))
   return
end function TA_CKSP_Lookback

integer function TA_CKSP(startIdx, endIdx, inHigh, inLow, inClose, optInTimePeriod, optInMultiplier, optInStopPeriod, outBegIdx,  &
   outNBElement, outHighStop, outLowStop) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInMultiplier
   integer, value :: optInStopPeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outHighStop(0:)
   real(dp), intent(inout) :: outLowStop(0:)
   real(dp) :: local_hhBuf(0:30 - 1)
   real(dp), allocatable :: hhBuf(:)
   integer :: hhBuf_Idx
   integer :: maxIdx_hhBuf
   real(dp) :: local_llBuf(0:30 - 1)
   real(dp), allocatable :: llBuf(:)
   real(dp) :: local_hsBuf(0:30 - 1)
   real(dp), allocatable :: hsBuf(:)
   integer :: hsBuf_Idx
   integer :: maxIdx_hsBuf
   real(dp) :: local_lsBuf(0:30 - 1)
   real(dp), allocatable :: lsBuf(:)
   integer :: i
   integer :: ip
   integer :: iq
   integer :: today
   integer :: outIdx
   integer :: lookbackTotal
   integer :: lastP
   integer :: lastQ
   real(dp) :: prevATR
   real(dp) :: periodTotal
   real(dp) :: wAlpha
   real(dp) :: wBeta
   real(dp) :: val2
   real(dp) :: val3
   real(dp) :: greatest
   real(dp) :: tempCY
   real(dp) :: tempLT
   real(dp) :: tempHT
   real(dp) :: tempReal
   real(dp) :: hhPre
   real(dp) :: llPre
   real(dp) :: hsPre
   real(dp) :: lsPre
   real(dp) :: sufHi
   real(dp) :: sufLo
   real(dp) :: highest
   real(dp) :: lowest
   real(dp) :: band
   real(dp) :: highStop
   real(dp) :: lowStop
   logical :: ta_cond
   ta_ret = 0
   if (allocated(hhBuf)) deallocate (hhBuf)
   allocate (hhBuf(0:(30) - 1))
   if (allocated(llBuf)) deallocate (llBuf)
   allocate (llBuf(0:(30) - 1))
   if (allocated(hsBuf)) deallocate (hsBuf)
   allocate (hsBuf(0:(30) - 1))
   if (allocated(lsBuf)) deallocate (lsBuf)
   allocate (lsBuf(0:(30) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInMultiplier == (-4e+37_dp)) then
      optInMultiplier = 1
   else if (.not. ((optInMultiplier >= 0e0_dp) .and. (optInMultiplier <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInStopPeriod == TA_INTEGER_DEFAULT) then
      optInStopPeriod = 9
   else if ((optInStopPeriod < 1) .or. (optInStopPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_CKSP_Lookback(optInTimePeriod, optInMultiplier, optInStopPeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 474
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(hhBuf)) deallocate (hhBuf)
      allocate (hhBuf(0:optInTimePeriod - 1))
      if (.not. allocated(hhBuf)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(hhBuf)) deallocate (hhBuf)
      allocate (hhBuf(0:(30) - 1))
   end if
   maxIdx_hhBuf = optInTimePeriod - 1
   hhBuf_Idx = 0
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 475
      return
   end if
   if (optInTimePeriod > ((30))) then
      if (allocated(llBuf)) deallocate (llBuf)
      allocate (llBuf(0:optInTimePeriod - 1))
      if (.not. allocated(llBuf)) then
         if (allocated(hhBuf)) then
            if (allocated(hhBuf)) deallocate (hhBuf)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(llBuf)) deallocate (llBuf)
      allocate (llBuf(0:(30) - 1))
   end if
   if (optInStopPeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 476
      return
   end if
   if (optInStopPeriod > ((30))) then
      if (allocated(hsBuf)) deallocate (hsBuf)
      allocate (hsBuf(0:optInStopPeriod - 1))
      if (.not. allocated(hsBuf)) then
         if (allocated(hhBuf)) then
            if (allocated(hhBuf)) deallocate (hhBuf)
         end if
         if (allocated(llBuf)) then
            if (allocated(llBuf)) deallocate (llBuf)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(hsBuf)) deallocate (hsBuf)
      allocate (hsBuf(0:(30) - 1))
   end if
   maxIdx_hsBuf = optInStopPeriod - 1
   hsBuf_Idx = 0
   if (optInStopPeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 477
      return
   end if
   if (optInStopPeriod > ((30))) then
      if (allocated(lsBuf)) deallocate (lsBuf)
      allocate (lsBuf(0:optInStopPeriod - 1))
      if (.not. allocated(lsBuf)) then
         if (allocated(hhBuf)) then
            if (allocated(hhBuf)) deallocate (hhBuf)
         end if
         if (allocated(llBuf)) then
            if (allocated(llBuf)) deallocate (llBuf)
         end if
         if (allocated(hsBuf)) then
            if (allocated(hsBuf)) deallocate (hsBuf)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(lsBuf)) deallocate (lsBuf)
      allocate (lsBuf(0:(30) - 1))
   end if
   lastP = optInTimePeriod - 1
   lastQ = optInStopPeriod - 1
   wBeta = real((optInTimePeriod - 1), dp) / real(optInTimePeriod, dp)
   wAlpha = 1.0_dp - wBeta
   today = (startIdx - lookbackTotal) + 1
   periodTotal = 0.0_dp
   i = optInTimePeriod
   do
      ta_cond = i > 0
      i = i - 1
      if (.not. ta_cond) exit
      tempLT = inLow(today)
      tempHT = inHigh(today)
      tempCY = inClose((today - 1))
      greatest = tempHT - tempLT
      val2 = abs((tempCY - tempHT))
      if (val2 > greatest) then
         greatest = val2
      end if
      val3 = abs((tempCY - tempLT))
      if (val3 > greatest) then
         greatest = val3
      end if
      periodTotal = periodTotal + greatest
      today = today + 1
   end do
   prevATR = periodTotal / optInTimePeriod
   i = (lookbackTotal - lastQ) - optInTimePeriod
   do while (i /= 0)
      tempLT = inLow(today)
      tempHT = inHigh(today)
      tempCY = inClose((today - 1))
      greatest = tempHT - tempLT
      val2 = abs((tempCY - tempHT))
      if (val2 > greatest) then
         greatest = val2
      end if
      val3 = abs((tempCY - tempLT))
      if (val3 > greatest) then
         greatest = val3
      end if
      prevATR = ieee_fma(wBeta, prevATR, (wAlpha * greatest))
      today = today + 1
      i = i - 1
   end do
   highest = inHigh((today - 1))
   lowest = inLow((today - 1))
   hhBuf(lastP) = highest
   llBuf(lastP) = lowest
   ip = lastP
   do while (ip > 0)
      ip = ip - 1
      tempHT = inHigh((((today - 1) - lastP) + ip))
      tempLT = inLow((((today - 1) - lastP) + ip))
      if (tempHT > highest) then
         highest = tempHT
      end if
      if (tempLT < lowest) then
         lowest = tempLT
      end if
      hhBuf(ip) = highest
      llBuf(ip) = lowest
   end do
   hhPre = highest
   llPre = lowest
   band = optInMultiplier * prevATR
   highStop = highest - band
   lowStop = lowest + band
   hsPre = highStop
   lsPre = lowStop
   hsBuf(hsBuf_Idx) = highStop
   lsBuf(hsBuf_Idx) = lowStop
   hsBuf_Idx = hsBuf_Idx + 1
   if (hsBuf_Idx > maxIdx_hsBuf) then
      hsBuf_Idx = 0
   end if
   do while (today <= startIdx)
      tempLT = inLow(today)
      tempHT = inHigh(today)
      tempCY = inClose((today - 1))
      greatest = tempHT - tempLT
      val2 = abs((tempCY - tempHT))
      if (val2 > greatest) then
         greatest = val2
      end if
      val3 = abs((tempCY - tempLT))
      if (val3 > greatest) then
         greatest = val3
      end if
      prevATR = ieee_fma(wBeta, prevATR, (wAlpha * greatest))
      highest = hhPre
      lowest = llPre
      if (tempHT > highest) then
         highest = tempHT
      end if
      if (tempLT < lowest) then
         lowest = tempLT
      end if
      if (hhBuf_Idx == 0) then
         highest = tempHT
         lowest = tempLT
      end if
      hhPre = highest
      llPre = lowest
      if (hhBuf_Idx < lastP) then
         tempReal = hhBuf((hhBuf_Idx + 1))
         if (tempReal > highest) then
            highest = tempReal
         end if
         tempReal = llBuf((hhBuf_Idx + 1))
         if (tempReal < lowest) then
            lowest = tempReal
         end if
      end if
      hhBuf(hhBuf_Idx) = tempHT
      llBuf(hhBuf_Idx) = tempLT
      hhBuf_Idx = hhBuf_Idx + 1
      if (hhBuf_Idx > maxIdx_hhBuf) then
         hhBuf_Idx = 0
      end if
      if (hhBuf_Idx == 0) then
         sufHi = hhBuf(lastP)
         sufLo = llBuf(lastP)
         ip = lastP
         do while (ip > 1)
            ip = ip - 1
            tempReal = hhBuf(ip)
            if (tempReal > sufHi) then
               sufHi = tempReal
            end if
            hhBuf(ip) = sufHi
            tempReal = llBuf(ip)
            if (tempReal < sufLo) then
               sufLo = tempReal
            end if
            llBuf(ip) = sufLo
         end do
      end if
      band = optInMultiplier * prevATR
      highStop = highest - band
      lowStop = lowest + band
      if (highStop > hsPre) then
         hsPre = highStop
      end if
      if (lowStop < lsPre) then
         lsPre = lowStop
      end if
      hsBuf(hsBuf_Idx) = highStop
      lsBuf(hsBuf_Idx) = lowStop
      hsBuf_Idx = hsBuf_Idx + 1
      if (hsBuf_Idx > maxIdx_hsBuf) then
         hsBuf_Idx = 0
      end if
      today = today + 1
   end do
   sufHi = hsBuf(lastQ)
   sufLo = lsBuf(lastQ)
   iq = lastQ
   do while (iq > 1)
      iq = iq - 1
      tempReal = hsBuf(iq)
      if (tempReal > sufHi) then
         sufHi = tempReal
      end if
      hsBuf(iq) = sufHi
      tempReal = lsBuf(iq)
      if (tempReal < sufLo) then
         sufLo = tempReal
      end if
      lsBuf(iq) = sufLo
   end do
   outHighStop(0) = hsPre
   outLowStop(0) = lsPre
   outIdx = 1
   do while (today <= endIdx)
      tempLT = inLow(today)
      tempHT = inHigh(today)
      tempCY = inClose((today - 1))
      greatest = tempHT - tempLT
      val2 = abs((tempCY - tempHT))
      if (val2 > greatest) then
         greatest = val2
      end if
      val3 = abs((tempCY - tempLT))
      if (val3 > greatest) then
         greatest = val3
      end if
      prevATR = ieee_fma(wBeta, prevATR, (wAlpha * greatest))
      highest = hhPre
      lowest = llPre
      if (tempHT > highest) then
         highest = tempHT
      end if
      if (tempLT < lowest) then
         lowest = tempLT
      end if
      if (hhBuf_Idx == 0) then
         highest = tempHT
         lowest = tempLT
      end if
      hhPre = highest
      llPre = lowest
      if (hhBuf_Idx < lastP) then
         tempReal = hhBuf((hhBuf_Idx + 1))
         if (tempReal > highest) then
            highest = tempReal
         end if
         tempReal = llBuf((hhBuf_Idx + 1))
         if (tempReal < lowest) then
            lowest = tempReal
         end if
      end if
      hhBuf(hhBuf_Idx) = tempHT
      llBuf(hhBuf_Idx) = tempLT
      hhBuf_Idx = hhBuf_Idx + 1
      if (hhBuf_Idx > maxIdx_hhBuf) then
         hhBuf_Idx = 0
      end if
      band = optInMultiplier * prevATR
      highStop = highest - band
      lowStop = lowest + band
      highest = hsPre
      lowest = lsPre
      if (highStop > highest) then
         highest = highStop
      end if
      if (lowStop < lowest) then
         lowest = lowStop
      end if
      if (hsBuf_Idx == 0) then
         highest = highStop
         lowest = lowStop
      end if
      hsPre = highest
      lsPre = lowest
      if (hsBuf_Idx < lastQ) then
         tempReal = hsBuf((hsBuf_Idx + 1))
         if (tempReal > highest) then
            highest = tempReal
         end if
         tempReal = lsBuf((hsBuf_Idx + 1))
         if (tempReal < lowest) then
            lowest = tempReal
         end if
      end if
      hsBuf(hsBuf_Idx) = highStop
      lsBuf(hsBuf_Idx) = lowStop
      hsBuf_Idx = hsBuf_Idx + 1
      if (hsBuf_Idx > maxIdx_hsBuf) then
         hsBuf_Idx = 0
      end if
      outHighStop(outIdx) = highest
      outLowStop(outIdx) = lowest
      if (hhBuf_Idx == 0) then
         sufHi = hhBuf(lastP)
         sufLo = llBuf(lastP)
         ip = lastP
         do while (ip > 1)
            ip = ip - 1
            tempReal = hhBuf(ip)
            if (tempReal > sufHi) then
               sufHi = tempReal
            end if
            hhBuf(ip) = sufHi
            tempReal = llBuf(ip)
            if (tempReal < sufLo) then
               sufLo = tempReal
            end if
            llBuf(ip) = sufLo
         end do
      end if
      if (hsBuf_Idx == 0) then
         sufHi = hsBuf(lastQ)
         sufLo = lsBuf(lastQ)
         iq = lastQ
         do while (iq > 1)
            iq = iq - 1
            tempReal = hsBuf(iq)
            if (tempReal > sufHi) then
               sufHi = tempReal
            end if
            hsBuf(iq) = sufHi
            tempReal = lsBuf(iq)
            if (tempReal < sufLo) then
               sufLo = tempReal
            end if
            lsBuf(iq) = sufLo
         end do
      end if
      outIdx = outIdx + 1
      today = today + 1
   end do
   if (allocated(hhBuf)) then
      if (allocated(hhBuf)) deallocate (hhBuf)
      if (allocated(hhBuf)) deallocate (hhBuf)
      allocate (hhBuf(0:(30) - 1))
   end if
   if (allocated(llBuf)) then
      if (allocated(llBuf)) deallocate (llBuf)
      if (allocated(llBuf)) deallocate (llBuf)
      allocate (llBuf(0:(30) - 1))
   end if
   if (allocated(hsBuf)) then
      if (allocated(hsBuf)) deallocate (hsBuf)
      if (allocated(hsBuf)) deallocate (hsBuf)
      allocate (hsBuf(0:(30) - 1))
   end if
   if (allocated(lsBuf)) then
      if (allocated(lsBuf)) deallocate (lsBuf)
      if (allocated(lsBuf)) deallocate (lsBuf)
      allocate (lsBuf(0:(30) - 1))
   end if
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CKSP

end module ta_func_cksp
