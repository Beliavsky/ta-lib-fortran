!> Beta (Statistic Functions): TA-Lib's TA_BETA,
!> translated from its C source (src/ta_func/ta_BETA.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_beta
use ta_common
use ta_defs
implicit none
private
public :: TA_BETA_Lookback, TA_BETA

contains

integer function TA_BETA_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 5
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod
   return
end function TA_BETA_Lookback

integer function TA_BETA(startIdx, endIdx, inReal0, inReal1, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal0(0:)
   real(dp), intent(in) :: inReal1(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: S_xx
   real(dp) :: S_xy
   real(dp) :: S_x
   real(dp) :: S_y
   real(dp) :: last_price_x
   real(dp) :: last_price_y
   real(dp) :: trailing_last_price_x
   real(dp) :: trailing_last_price_y
   real(dp) :: tmp_real
   real(dp) :: shift_x
   real(dp) :: shift_y
   real(dp) :: denom
   real(dp) :: denom_scale
   real(dp) :: prev_x
   real(dp) :: leaving_xx
   real(dp) :: leaving_yy
   real(dp) :: S_yy
   real(dp) :: prev_y
   integer :: j
   integer :: windowStart
   integer :: barsSinceReseed
   real(dp) :: x
   real(dp) :: y
   real(dp) :: n
   integer :: i
   integer :: outIdx
   integer :: trailingIdx
   integer :: nbInitialElementNeeded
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
      optInTimePeriod = 5
   else if ((optInTimePeriod < 1) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   S_xx = 0.0_dp
   S_xy = 0.0_dp
   S_x = 0.0_dp
   S_y = 0.0_dp
   last_price_x = 0.0_dp
   last_price_y = 0.0_dp
   trailing_last_price_x = 0.0_dp
   trailing_last_price_y = 0.0_dp
   tmp_real = 0.0_dp
   shift_x = 0.0_dp
   shift_y = 0.0_dp
   denom = 0.0_dp
   denom_scale = 0.0_dp
   prev_x = 0.0_dp
   leaving_xx = 0.0_dp
   leaving_yy = 0.0_dp
   S_yy = 0.0_dp
   prev_y = 0.0_dp
   n = 0.0_dp
   nbInitialElementNeeded = optInTimePeriod
   if (startIdx < nbInitialElementNeeded) then
      startIdx = nbInitialElementNeeded
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   trailingIdx = startIdx - nbInitialElementNeeded
   trailing_last_price_x = inReal0(trailingIdx)
   last_price_x = trailing_last_price_x
   trailing_last_price_y = inReal1(trailingIdx)
   last_price_y = trailing_last_price_y
   trailingIdx = trailingIdx + 1
   i = trailingIdx
   if (last_price_x /= 0.0_dp) then
      shift_x = (inReal0(i) - last_price_x) / last_price_x
   end if
   if (last_price_y /= 0.0_dp) then
      shift_y = (inReal1(i) - last_price_y) / last_price_y
   end if
   do while (i < startIdx)
      tmp_real = inReal0(i)
      if (last_price_x /= 0.0_dp) then
         x = ((tmp_real - last_price_x) / last_price_x) - shift_x
      else
         x = -shift_x
      end if
      last_price_x = tmp_real
      tmp_real = inReal1(i)
      i = i + 1
      if (last_price_y /= 0.0_dp) then
         y = ((tmp_real - last_price_y) / last_price_y) - shift_y
      else
         y = -shift_y
      end if
      last_price_y = tmp_real
      S_xx = S_xx + (x * x)
      S_yy = S_yy + (y * y)
      S_xy = S_xy + (x * y)
      S_x = S_x + x
      S_y = S_y + y
   end do
   outIdx = 0
   n = real(optInTimePeriod, dp)
   barsSinceReseed = 32 * optInTimePeriod
   do
      tmp_real = inReal0(i)
      if (last_price_x /= 0.0_dp) then
         x = ((tmp_real - last_price_x) / last_price_x) - shift_x
      else
         x = -shift_x
      end if
      last_price_x = tmp_real
      tmp_real = inReal1(i)
      i = i + 1
      if (last_price_y /= 0.0_dp) then
         y = ((tmp_real - last_price_y) / last_price_y) - shift_y
      else
         y = -shift_y
      end if
      last_price_y = tmp_real
      S_xx = S_xx + (x * x)
      S_yy = S_yy + (y * y)
      S_xy = S_xy + (x * y)
      S_x = S_x + x
      S_y = S_y + y
      denom_scale = n * S_xx
      denom = denom_scale - (S_x * S_x)
      barsSinceReseed = barsSinceReseed - 1
      if ((((denom < (0.000001_dp * denom_scale)) .or. (leaving_xx > (1000.0_dp * S_xx))) .or. (leaving_yy > (1000.0_dp * S_yy)))  &
         .or. (barsSinceReseed <= 0)) then
         barsSinceReseed = 32 * optInTimePeriod
         windowStart = trailingIdx
         prev_x = trailing_last_price_x
         prev_y = trailing_last_price_y
         tmp_real = 0.0_dp
         shift_y = 0.0_dp
         do j = windowStart, i - 1
            if (prev_x /= 0.0_dp) then
               tmp_real = tmp_real + ((inReal0(j) - prev_x) / prev_x)
            end if
            prev_x = inReal0(j)
            if (prev_y /= 0.0_dp) then
               shift_y = shift_y + ((inReal1(j) - prev_y) / prev_y)
            end if
            prev_y = inReal1(j)
         end do
         shift_x = tmp_real / n
         shift_y = shift_y / n
         prev_x = trailing_last_price_x
         prev_y = trailing_last_price_y
         S_xx = 0.0_dp
         S_yy = 0.0_dp
         S_xy = 0.0_dp
         S_x = 0.0_dp
         S_y = 0.0_dp
         do j = windowStart, i - 1
            if (prev_x /= 0.0_dp) then
               x = ((inReal0(j) - prev_x) / prev_x) - shift_x
            else
               x = -shift_x
            end if
            prev_x = inReal0(j)
            if (prev_y /= 0.0_dp) then
               y = ((inReal1(j) - prev_y) / prev_y) - shift_y
            else
               y = -shift_y
            end if
            prev_y = inReal1(j)
            S_xx = S_xx + (x * x)
            S_yy = S_yy + (y * y)
            S_xy = S_xy + (x * y)
            S_x = S_x + x
            S_y = S_y + y
         end do
         denom_scale = n * S_xx
         denom = denom_scale - (S_x * S_x)
         if (denom < 0.0_dp) then
            denom = 0.0_dp
         end if
      end if
      tmp_real = inReal0(trailingIdx)
      if (trailing_last_price_x /= 0.0_dp) then
         x = ((tmp_real - trailing_last_price_x) / trailing_last_price_x) - shift_x
      else
         x = -shift_x
      end if
      trailing_last_price_x = tmp_real
      tmp_real = inReal1(trailingIdx)
      trailingIdx = trailingIdx + 1
      if (trailing_last_price_y /= 0.0_dp) then
         y = ((tmp_real - trailing_last_price_y) / trailing_last_price_y) - shift_y
      else
         y = -shift_y
      end if
      trailing_last_price_y = tmp_real
      if (denom > (0.00000000000001_dp * denom_scale)) then
         outReal(outIdx) = ((n * S_xy) - (S_x * S_y)) / denom
         outIdx = outIdx + 1
      else
         outReal(outIdx) = 0.0_dp
         outIdx = outIdx + 1
      end if
      leaving_xx = x * x
      leaving_yy = y * y
      S_xx = S_xx - (x * x)
      S_yy = S_yy - (y * y)
      S_xy = S_xy - (x * y)
      S_x = S_x - x
      S_y = S_y - y
      if (.not. (i <= endIdx)) exit
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   ta_ret = TA_SUCCESS
   return
end function TA_BETA

end module ta_func_beta
