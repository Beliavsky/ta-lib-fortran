!> Moving average (Overlap Studies): TA-Lib's TA_MA,
!> translated from its C source (src/ta_func/ta_MA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_ma
use ta_common
use ta_defs
use ta_func_alma
use ta_func_dema
use ta_func_ema
use ta_func_hma
use ta_func_kama
use ta_func_mama
use ta_func_rma
use ta_func_sma
use ta_func_ssf
use ta_func_t3
use ta_func_tema
use ta_func_trima
use ta_func_vidya
use ta_func_wma
use ta_func_zlema
implicit none
private
public :: TA_MA_Lookback, TA_MA

contains

integer function TA_MA_Lookback(optInTimePeriod, optInMAType) result(ta_ret)
   integer, value :: optInTimePeriod
   integer, value :: optInMAType
   integer :: retValue
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 30
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if ((optInMAType == TA_INTEGER_DEFAULT) .or. (optInMAType == TA_MAType_DEFAULT)) then
      optInMAType = 0
   else if ((optInMAType < 0) .or. (optInMAType > 16)) then
      ta_ret = -1
      return
   end if
   if ((optInTimePeriod <= 1) .or. (optInMAType == TA_MAType_DISABLED)) then
      ta_ret = 0
      return
   end if
   select case (optInMAType)
   case (TA_MAType_SMA)
      retValue = TA_SMA_Lookback(optInTimePeriod)
   case (TA_MAType_EMA)
      retValue = TA_EMA_Lookback(optInTimePeriod)
   case (TA_MAType_WMA)
      retValue = TA_WMA_Lookback(optInTimePeriod)
   case (TA_MAType_DEMA)
      retValue = TA_DEMA_Lookback(optInTimePeriod)
   case (TA_MAType_TEMA)
      retValue = TA_TEMA_Lookback(optInTimePeriod)
   case (TA_MAType_TRIMA)
      retValue = TA_TRIMA_Lookback(optInTimePeriod)
   case (TA_MAType_KAMA)
      retValue = TA_KAMA_Lookback(optInTimePeriod)
   case (TA_MAType_MAMA)
      retValue = TA_MAMA_Lookback(0.5_dp, 0.05_dp)
   case (TA_MAType_T3)
      retValue = TA_T3_Lookback(optInTimePeriod, 0.7_dp)
   case (TA_MAType_HMA)
      retValue = TA_HMA_Lookback(optInTimePeriod)
   case (TA_MAType_ZLEMA)
      retValue = TA_ZLEMA_Lookback(optInTimePeriod)
   case (TA_MAType_RMA)
      retValue = TA_RMA_Lookback(optInTimePeriod)
   case (TA_MAType_VIDYA)
      retValue = TA_VIDYA_Lookback(optInTimePeriod, (((3 * optInTimePeriod) + 2) / 4))
   case (TA_MAType_ALMA)
      retValue = TA_ALMA_Lookback(optInTimePeriod, 6.0_dp, 0.85_dp)
   case (TA_MAType_SSF)
      retValue = TA_SSF_Lookback(optInTimePeriod)
   case default
      retValue = 0
   end select
   ta_ret = retValue
   return
end function TA_MA_Lookback

integer function TA_MA(startIdx, endIdx, inReal, optInTimePeriod, optInMAType, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, value :: optInMAType
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp), allocatable :: famaScratch(:)
   integer :: retCode
   integer :: nbElement
   integer :: outIdx
   integer :: todayIdx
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
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if ((optInMAType == TA_INTEGER_DEFAULT) .or. (optInMAType == TA_MAType_DEFAULT)) then
      optInMAType = 0
   else if ((optInMAType < 0) .or. (optInMAType > 16)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (TA_MA_Lookback(optInTimePeriod, optInMAType) > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if ((optInTimePeriod == 1) .or. (optInMAType == TA_MAType_DISABLED)) then
      nbElement = (endIdx - startIdx) + 1
      outNBElement = nbElement
      todayIdx = startIdx
      outIdx = 0
      do
         if (.not. (outIdx < nbElement)) exit
         outReal(outIdx) = inReal(todayIdx)
         outIdx = outIdx + 1
         todayIdx = todayIdx + 1
      end do
      outBegIdx = startIdx
      ta_ret = TA_SUCCESS
      return
   end if
   select case (optInMAType)
   case (TA_MAType_SMA)
      retCode = TA_SMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal)
   case (TA_MAType_EMA)
      retCode = TA_EMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal)
   case (TA_MAType_WMA)
      retCode = TA_WMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal)
   case (TA_MAType_DEMA)
      retCode = TA_DEMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal)
   case (TA_MAType_TEMA)
      retCode = TA_TEMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal)
   case (TA_MAType_TRIMA)
      retCode = TA_TRIMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal)
   case (TA_MAType_KAMA)
      retCode = TA_KAMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal)
   case (TA_MAType_MAMA)
      if (allocated(famaScratch)) deallocate (famaScratch)
      allocate (famaScratch(0:((endIdx - startIdx) + 1) - 1))
      if (.not. allocated(famaScratch)) then
         outBegIdx = 0
         outNBElement = 0
         ta_ret = TA_ALLOC_ERR
         return
      end if
      retCode = TA_MAMA(startIdx, endIdx, inReal, 0.5_dp, 0.05_dp, outBegIdx, outNBElement, outReal, famaScratch)
      if (allocated(famaScratch)) deallocate (famaScratch)
   case (TA_MAType_T3)
      retCode = TA_T3(startIdx, endIdx, inReal, optInTimePeriod, 0.7_dp, outBegIdx, outNBElement, outReal)
   case (TA_MAType_HMA)
      retCode = TA_HMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal)
   case (TA_MAType_ZLEMA)
      retCode = TA_ZLEMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal)
   case (TA_MAType_RMA)
      retCode = TA_RMA(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal)
   case (TA_MAType_VIDYA)
      retCode = TA_VIDYA(startIdx, endIdx, inReal, optInTimePeriod, (((3 * optInTimePeriod) + 2) / 4), outBegIdx, outNBElement,  &
         outReal)
   case (TA_MAType_ALMA)
      retCode = TA_ALMA(startIdx, endIdx, inReal, optInTimePeriod, 6.0_dp, 0.85_dp, outBegIdx, outNBElement, outReal)
   case (TA_MAType_SSF)
      retCode = TA_SSF(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal)
   case default
      retCode = TA_BAD_PARAM
   end select
   ta_ret = retCode
   return
end function TA_MA

end module ta_func_ma
