!> Squeeze Momentum and Level (Momentum Indicators): TA-Lib's TA_SQZMOM,
!> translated from its C source (src/ta_func/ta_SQZMOM.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_sqzmom
use ta_common
use ta_defs
use ta_func_linearreg
use ta_func_midprice
use ta_func_sma
use ta_func_stddev
use ta_func_trange
implicit none
private
public :: TA_SQZMOM_Lookback, TA_SQZMOM

contains

integer function TA_SQZMOM_Lookback(optInBBPeriod, optInNbDev, optInKCPeriod, optInFactorWide, optInFactorNormal,  &
   optInFactorNarrow) result(ta_ret)
   integer, value :: optInBBPeriod
   real(dp), value :: optInNbDev
   integer, value :: optInKCPeriod
   real(dp), value :: optInFactorWide
   real(dp), value :: optInFactorNormal
   real(dp), value :: optInFactorNarrow
   integer :: lookbackTotal
   integer :: leg
   ta_ret = 0
   if (optInBBPeriod == TA_INTEGER_DEFAULT) then
      optInBBPeriod = 20
   else if ((optInBBPeriod < 2) .or. (optInBBPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInNbDev == (-4e+37_dp)) then
      optInNbDev = 2
   else if (.not. ((optInNbDev >= 0e0_dp) .and. (optInNbDev <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInKCPeriod == TA_INTEGER_DEFAULT) then
      optInKCPeriod = 20
   else if ((optInKCPeriod < 2) .or. (optInKCPeriod > 100000)) then
      ta_ret = -1
      return
   end if
   if (optInFactorWide == (-4e+37_dp)) then
      optInFactorWide = 2
   else if (.not. ((optInFactorWide >= 0e0_dp) .and. (optInFactorWide <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInFactorNormal == (-4e+37_dp)) then
      optInFactorNormal = 1.5_dp
   else if (.not. ((optInFactorNormal >= 0e0_dp) .and. (optInFactorNormal <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if (optInFactorNarrow == (-4e+37_dp)) then
      optInFactorNarrow = 1
   else if (.not. ((optInFactorNarrow >= 0e0_dp) .and. (optInFactorNarrow <= 3e+37_dp))) then
      ta_ret = -1
      return
   end if
   if ((optInFactorNormal > optInFactorWide) .or. (optInFactorNarrow > optInFactorNormal)) then
      ta_ret = -1
      return
   end if
   lookbackTotal = TA_SMA_Lookback(optInBBPeriod)
   leg = TA_STDDEV_Lookback(optInBBPeriod, 1.0_dp)
   if (leg > lookbackTotal) then
      lookbackTotal = leg
   end if
   leg = TA_TRANGE_Lookback() + TA_SMA_Lookback(optInKCPeriod)
   if (leg > lookbackTotal) then
      lookbackTotal = leg
   end if
   leg = TA_MIDPRICE_Lookback(optInKCPeriod) + TA_LINEARREG_Lookback(optInKCPeriod)
   if (leg > lookbackTotal) then
      lookbackTotal = leg
   end if
   ta_ret = lookbackTotal
   return
end function TA_SQZMOM_Lookback

integer function TA_SQZMOM(startIdx, endIdx, inHigh, inLow, inClose, optInBBPeriod, optInNbDev, optInKCPeriod, optInFactorWide,  &
   optInFactorNormal, optInFactorNarrow, outBegIdx, outNBElement, outMomentum, outSqueeze) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inHigh(0:)
   real(dp), intent(in) :: inLow(0:)
   real(dp), intent(in) :: inClose(0:)
   integer, value :: optInBBPeriod
   real(dp), value :: optInNbDev
   integer, value :: optInKCPeriod
   real(dp), value :: optInFactorWide
   real(dp), value :: optInFactorNormal
   real(dp), value :: optInFactorNarrow
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outMomentum(0:)
   integer, intent(inout) :: outSqueeze(0:)
   integer :: retCode
   integer :: lookbackTotal
   integer :: stageLookback
   integer :: stageIdx
   integer :: stageLen
   integer :: i
   integer :: n
   integer :: tempBegIdx
   integer :: tempNbElement
   integer :: kcmNb
   integer :: sdNb
   integer :: kcmShift
   real(dp), allocatable :: tempDev(:)
   real(dp), allocatable :: tempWork(:)
   real(dp), allocatable :: tempKCM(:)
   real(dp), allocatable :: tempMid(:)
   real(dp), allocatable :: tempSD(:)
   real(dp) :: dev
   real(dp) :: up
   real(dp) :: lo
   real(dp) :: centre
   real(dp) :: band
   ta_ret = 0
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInBBPeriod == TA_INTEGER_DEFAULT) then
      optInBBPeriod = 20
   else if ((optInBBPeriod < 2) .or. (optInBBPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInNbDev == (-4e+37_dp)) then
      optInNbDev = 2
   else if (.not. ((optInNbDev >= 0e0_dp) .and. (optInNbDev <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInKCPeriod == TA_INTEGER_DEFAULT) then
      optInKCPeriod = 20
   else if ((optInKCPeriod < 2) .or. (optInKCPeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInFactorWide == (-4e+37_dp)) then
      optInFactorWide = 2
   else if (.not. ((optInFactorWide >= 0e0_dp) .and. (optInFactorWide <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInFactorNormal == (-4e+37_dp)) then
      optInFactorNormal = 1.5_dp
   else if (.not. ((optInFactorNormal >= 0e0_dp) .and. (optInFactorNormal <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInFactorNarrow == (-4e+37_dp)) then
      optInFactorNarrow = 1
   else if (.not. ((optInFactorNarrow >= 0e0_dp) .and. (optInFactorNarrow <= 3e+37_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInFactorNormal > optInFactorWide) .or. (optInFactorNarrow > optInFactorNormal)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = TA_SQZMOM_Lookback(optInBBPeriod, optInNbDev, optInKCPeriod, optInFactorWide, optInFactorNormal,  &
      optInFactorNarrow)
   if (lookbackTotal > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   n = (endIdx - startIdx) + 1
   stageLookback = TA_LINEARREG_Lookback(optInKCPeriod)
   stageIdx = startIdx - stageLookback
   stageLen = n + stageLookback
   if (allocated(tempDev)) deallocate (tempDev)
   allocate (tempDev(0:stageLen - 1))
   if (.not. allocated(tempDev)) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   if (allocated(tempWork)) deallocate (tempWork)
   allocate (tempWork(0:stageLen - 1))
   if (.not. allocated(tempWork)) then
      if (allocated(tempDev)) deallocate (tempDev)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   if (allocated(tempKCM)) deallocate (tempKCM)
   allocate (tempKCM(0:stageLen - 1))
   if (.not. allocated(tempKCM)) then
      if (allocated(tempDev)) deallocate (tempDev)
      if (allocated(tempWork)) deallocate (tempWork)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   if (allocated(tempMid)) deallocate (tempMid)
   allocate (tempMid(0:n - 1))
   if (.not. allocated(tempMid)) then
      if (allocated(tempDev)) deallocate (tempDev)
      if (allocated(tempWork)) deallocate (tempWork)
      if (allocated(tempKCM)) deallocate (tempKCM)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   if (allocated(tempSD)) deallocate (tempSD)
   allocate (tempSD(0:n - 1))
   if (.not. allocated(tempSD)) then
      if (allocated(tempDev)) deallocate (tempDev)
      if (allocated(tempWork)) deallocate (tempWork)
      if (allocated(tempKCM)) deallocate (tempKCM)
      if (allocated(tempMid)) deallocate (tempMid)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_ALLOC_ERR
      return
   end if
   retCode = TA_MIDPRICE(stageIdx, endIdx, inHigh, inLow, optInKCPeriod, outBegIdx, outNBElement, tempDev)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempDev)) deallocate (tempDev)
      if (allocated(tempWork)) deallocate (tempWork)
      if (allocated(tempKCM)) deallocate (tempKCM)
      if (allocated(tempMid)) deallocate (tempMid)
      if (allocated(tempSD)) deallocate (tempSD)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_SMA(stageIdx, endIdx, inClose, optInKCPeriod, tempBegIdx, kcmNb, tempKCM)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempDev)) deallocate (tempDev)
      if (allocated(tempWork)) deallocate (tempWork)
      if (allocated(tempKCM)) deallocate (tempKCM)
      if (allocated(tempMid)) deallocate (tempMid)
      if (allocated(tempSD)) deallocate (tempSD)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   do i = 0, stageLen - 1
      tempDev(i) = inClose((outBegIdx + i)) - ((tempDev(i) + tempKCM(i)) / 2.0_dp)
   end do
   retCode = TA_TRANGE(stageIdx, endIdx, inHigh, inLow, inClose, tempBegIdx, tempNbElement, tempWork)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempDev)) deallocate (tempDev)
      if (allocated(tempWork)) deallocate (tempWork)
      if (allocated(tempKCM)) deallocate (tempKCM)
      if (allocated(tempMid)) deallocate (tempMid)
      if (allocated(tempSD)) deallocate (tempSD)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_SMA(0, (stageLen - 1), (tempWork), optInKCPeriod, tempBegIdx, tempNbElement, tempWork)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempDev)) deallocate (tempDev)
      if (allocated(tempWork)) deallocate (tempWork)
      if (allocated(tempKCM)) deallocate (tempKCM)
      if (allocated(tempMid)) deallocate (tempMid)
      if (allocated(tempSD)) deallocate (tempSD)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_SMA(startIdx, endIdx, inClose, optInBBPeriod, tempBegIdx, tempNbElement, tempMid)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempDev)) deallocate (tempDev)
      if (allocated(tempWork)) deallocate (tempWork)
      if (allocated(tempKCM)) deallocate (tempKCM)
      if (allocated(tempMid)) deallocate (tempMid)
      if (allocated(tempSD)) deallocate (tempSD)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   retCode = TA_STDDEV(startIdx, endIdx, inClose, optInBBPeriod, 1.0_dp, tempBegIdx, sdNb, tempSD)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempDev)) deallocate (tempDev)
      if (allocated(tempWork)) deallocate (tempWork)
      if (allocated(tempKCM)) deallocate (tempKCM)
      if (allocated(tempMid)) deallocate (tempMid)
      if (allocated(tempSD)) deallocate (tempSD)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   kcmShift = kcmNb - sdNb
   retCode = TA_LINEARREG(0, (stageLen - 1), tempDev, optInKCPeriod, tempBegIdx, tempNbElement, outMomentum)
   if (retCode /= TA_SUCCESS) then
      if (allocated(tempDev)) deallocate (tempDev)
      if (allocated(tempWork)) deallocate (tempWork)
      if (allocated(tempKCM)) deallocate (tempKCM)
      if (allocated(tempMid)) deallocate (tempMid)
      if (allocated(tempSD)) deallocate (tempSD)
      outBegIdx = 0
      outNBElement = 0
      ta_ret = retCode
      return
   end if
   do i = 0, n - 1
      dev = tempSD(i) * optInNbDev
      up = tempMid(i) + dev
      lo = tempMid(i) - dev
      centre = tempKCM((i + kcmShift))
      band = tempWork(i)
      outSqueeze(i) = ieor(3, iand(ieor(ieor(2, iand(ieor(ieor(1, iand(ieor(iand((-1), (-merge(1, 0, ((lo < (centre -  &
         (optInFactorWide * band))) .and. (up > (centre + (optInFactorWide * band))))))), 1), (merge(1, 0, ((lo > (centre -  &
         (optInFactorWide * band))) .and. (up < (centre + (optInFactorWide * band))))) - 1))), 2), (merge(1, 0, ((lo > (centre -  &
         (optInFactorNormal * band))) .and. (up < (centre + (optInFactorNormal * band))))) - 1))), 3), (merge(1, 0, ((lo >  &
         (centre - (optInFactorNarrow * band))) .and. (up < (centre + (optInFactorNarrow * band))))) - 1)))
   end do
   if (allocated(tempDev)) deallocate (tempDev)
   if (allocated(tempWork)) deallocate (tempWork)
   if (allocated(tempKCM)) deallocate (tempKCM)
   if (allocated(tempMid)) deallocate (tempMid)
   if (allocated(tempSD)) deallocate (tempSD)
   outBegIdx = startIdx
   outNBElement = n
   ta_ret = TA_SUCCESS
   return
end function TA_SQZMOM

end module ta_func_sqzmom
