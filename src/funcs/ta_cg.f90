!> Center of Gravity Oscillator (Momentum Indicators): TA-Lib's TA_CG,
!> translated from its C source (src/ta_func/ta_CG.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_cg
use ta_common
use ta_defs
implicit none
private
public :: TA_CG_Lookback, TA_CG

contains

integer function TA_CG_Lookback(optInTimePeriod) result(ta_ret)
   integer, value :: optInTimePeriod
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 10
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_CG_Lookback

integer function TA_CG(startIdx, endIdx, inReal, optInTimePeriod, outBegIdx, outNBElement, outReal) result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   integer :: today
   integer :: outIdx
   integer :: lookbackTotal
   integer :: trailingIdx
   integer :: j
   integer :: k
   integer :: limbs
   integer :: fits
   integer :: maxAt
   integer :: failAt
   integer :: stickyBars
   integer :: fit2Mid
   integer :: fit2Lo
   integer :: fit3Mid
   real(dp) :: num
   real(dp) :: den
   real(dp) :: value
   real(dp) :: periodDouble
   real(dp) :: flatValue
   real(dp) :: weightTotal
   real(dp) :: width2
   real(dp) :: width3
   real(dp) :: ylim2
   real(dp) :: ylim3
   real(dp) :: head2
   real(dp) :: head3
   real(dp) :: scale
   real(dp) :: width
   real(dp) :: invWidth
   real(dp) :: widthSq
   real(dp) :: invWidthSq
   real(dp) :: ylim
   real(dp) :: maxAbs
   real(dp) :: half
   real(dp) :: scale2Mid
   real(dp) :: scale2Lo
   real(dp) :: scale3Mid
   real(dp) :: scale3Lo
   real(dp) :: x
   real(dp) :: y
   real(dp) :: a
   real(dp) :: b
   real(dp) :: c
   real(dp) :: q
   real(dp) :: t
   real(dp) :: denA
   real(dp) :: denB
   real(dp) :: denC
   real(dp) :: numA
   real(dp) :: numB
   real(dp) :: numC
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
      optInTimePeriod = 10
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 100000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   outBegIdx = 0
   outNBElement = 0
   lookbackTotal = TA_CG_Lookback(optInTimePeriod)
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      ta_ret = TA_SUCCESS
      return
   end if
   periodDouble = real(optInTimePeriod, dp)
   flatValue = (-(periodDouble + 1.0_dp)) * 0.5_dp
   weightTotal = 1.0_dp
   do while (weightTotal < ((periodDouble * (periodDouble + 1.0_dp)) * 0.5_dp))
      weightTotal = weightTotal * 2.0_dp
   end do
   width2 = 9.007199254740992e15_dp / weightTotal
   ylim2 = (0.25_dp * width2) * width2
   width3 = width2
   if (width3 > 67108864.0_dp) then
      width3 = 67108864.0_dp
   end if
   ylim3 = ((0.25_dp * width2) * width3) * width3
   head2 = 1.0_dp
   do while (((head2 * head2) * 9.007199254740992e15_dp) < ylim2)
      head2 = head2 * 2.0_dp
   end do
   head3 = 1.0_dp
   do while (((head3 * head3) * 9.007199254740992e15_dp) < ylim3)
      head3 = head3 * 2.0_dp
   end do
   limbs = 0
   stickyBars = 0
   scale = 1.0_dp
   width = 1.0_dp
   invWidth = 1.0_dp
   widthSq = 1.0_dp
   invWidthSq = 1.0_dp
   ylim = 0.0_dp
   half = 1.0_dp
   denA = 0.0_dp
   denB = 0.0_dp
   denC = 0.0_dp
   numA = 0.0_dp
   numB = 0.0_dp
   numC = 0.0_dp
   num = 0.0_dp
   den = 0.0_dp
   outIdx = 0
   today = startIdx
   trailingIdx = startIdx - lookbackTotal
   do while (today <= endIdx)
      fits = 0
      x = inReal(today)
      y = x * scale
      if (limbs == 2) then
         if ((abs(y) < ylim) .and. ((y /= 0.0_dp) .or. (x == 0.0_dp))) then
            t = y * invWidth
            a = (t + 6.755399441055744e15_dp) - 6.755399441055744e15_dp
            t = a * width
            c = y - t
            if (((c + 6.755399441055744e15_dp) - 6.755399441055744e15_dp) == c) then
               denA = denA + a
               denC = denC + c
               numA = numA + denA
               numC = numC + denC
               fits = 1
            end if
         end if
      else if (limbs == 3) then
         if ((abs(y) < ylim) .and. ((y /= 0.0_dp) .or. (x == 0.0_dp))) then
            t = y * invWidthSq
            a = (t + 6.755399441055744e15_dp) - 6.755399441055744e15_dp
            t = a * widthSq
            q = y - t
            t = q * invWidth
            b = (t + 6.755399441055744e15_dp) - 6.755399441055744e15_dp
            t = b * width
            c = q - t
            if (((c + 6.755399441055744e15_dp) - 6.755399441055744e15_dp) == c) then
               denA = denA + a
               denB = denB + b
               denC = denC + c
               numA = numA + denA
               numB = numB + denB
               numC = numC + denC
               fits = 1
            end if
         end if
      end if
      if (((fits == 0) .and. (limbs == 0)) .and. (stickyBars > 0)) then
         stickyBars = stickyBars - 1
         num = 0.0_dp
         den = 0.0_dp
         do j = (today - lookbackTotal), today
            den = den + inReal(j)
            num = num + den
         end do
      else if (fits == 0) then
         maxAbs = 0.0_dp
         maxAt = 0
         k = 0
         do j = (today - lookbackTotal), today
            x = abs(inReal(j))
            if (x >= maxAbs) then
               maxAbs = x
               maxAt = k
            end if
            k = k + 1
         end do
         if ((maxAbs > 0.0_dp) .and. (maxAbs <= 1.7976931348623157e308_dp)) then
            do while ((half * 65536.0_dp) <= maxAbs)
               half = half * 65536.0_dp
            end do
            do while ((half * 2.0_dp) <= maxAbs)
               half = half * 2.0_dp
            end do
            do while (half > (maxAbs * 65536.0_dp))
               half = half * 0.0000152587890625_dp
            end do
            do while (half > maxAbs)
               half = half * 0.5_dp
            end do
         end if
         scale2Lo = (ylim2 * 0.5_dp) / half
         if (scale2Lo > 4.49423283715579e307_dp) then
            scale2Lo = 4.49423283715579e307_dp
         end if
         scale2Mid = scale2Lo / head2
         scale3Lo = (ylim3 * 0.5_dp) / half
         if (scale3Lo > 4.49423283715579e307_dp) then
            scale3Lo = 4.49423283715579e307_dp
         end if
         scale3Mid = scale3Lo / head3
         fit2Mid = 1
         fit2Lo = 1
         fit3Mid = 1
         failAt = -1
         num = 0.0_dp
         den = 0.0_dp
         k = 0
         do j = (today - lookbackTotal), today
            x = inReal(j)
            den = den + x
            num = num + den
            y = abs((x * scale2Mid))
            if (((.not. (y < ylim2)) .or. ((y < 4.503599627370496e15_dp) .and. (((y + 4.503599627370496e15_dp) -  &
               4.503599627370496e15_dp) /= y))) .or. ((y == 0.0_dp) .and. (x /= 0.0_dp))) then
               fit2Mid = 0
            end if
            y = abs((x * scale2Lo))
            if (((.not. (y < ylim2)) .or. ((y < 4.503599627370496e15_dp) .and. (((y + 4.503599627370496e15_dp) -  &
               4.503599627370496e15_dp) /= y))) .or. ((y == 0.0_dp) .and. (x /= 0.0_dp))) then
               fit2Lo = 0
            end if
            y = abs((x * scale3Mid))
            if (((.not. (y < ylim3)) .or. ((y < 4.503599627370496e15_dp) .and. (((y + 4.503599627370496e15_dp) -  &
               4.503599627370496e15_dp) /= y))) .or. ((y == 0.0_dp) .and. (x /= 0.0_dp))) then
               fit3Mid = 0
            end if
            y = abs((x * scale3Lo))
            if (((.not. (y < ylim3)) .or. ((y < 4.503599627370496e15_dp) .and. (((y + 4.503599627370496e15_dp) -  &
               4.503599627370496e15_dp) /= y))) .or. ((y == 0.0_dp) .and. (x /= 0.0_dp))) then
               failAt = k
            end if
            k = k + 1
         end do
         limbs = 0
         if (failAt >= 0) then
            if (failAt < maxAt) then
               stickyBars = failAt
            else
               stickyBars = maxAt
            end if
         else
            if ((fit2Mid == 1) .or. (fit2Lo == 1)) then
               limbs = 2
               width = width2
               ylim = ylim2
               if (fit2Mid == 1) then
                  scale = scale2Mid
               else
                  scale = scale2Lo
               end if
            else
               limbs = 3
               width = width3
               ylim = ylim3
               if (fit3Mid == 1) then
                  scale = scale3Mid
               else
                  scale = scale3Lo
               end if
            end if
            invWidth = 1.0_dp / width
            widthSq = width * width
            invWidthSq = invWidth * invWidth
            denA = 0.0_dp
            denB = 0.0_dp
            denC = 0.0_dp
            numA = 0.0_dp
            numB = 0.0_dp
            numC = 0.0_dp
            if (limbs == 2) then
               do j = (today - lookbackTotal), today
                  y = inReal(j) * scale
                  t = y * invWidth
                  a = (t + 6.755399441055744e15_dp) - 6.755399441055744e15_dp
                  t = a * width
                  c = y - t
                  denA = denA + a
                  denC = denC + c
                  numA = numA + denA
                  numC = numC + denC
               end do
            else
               do j = (today - lookbackTotal), today
                  y = inReal(j) * scale
                  t = y * invWidthSq
                  a = (t + 6.755399441055744e15_dp) - 6.755399441055744e15_dp
                  t = a * widthSq
                  q = y - t
                  t = q * invWidth
                  b = (t + 6.755399441055744e15_dp) - 6.755399441055744e15_dp
                  t = b * width
                  c = q - t
                  denA = denA + a
                  denB = denB + b
                  denC = denC + c
                  numA = numA + denA
                  numB = numB + denB
                  numC = numC + denC
               end do
            end if
         end if
      end if
      if (limbs == 2) then
         t = denA * width
         den = t + denC
         t = numA * width
         num = t + numC
      else if (limbs == 3) then
         t = denC * invWidth
         q = (t + 6.755399441055744e15_dp) - 6.755399441055744e15_dp
         b = denB + q
         t = q * width
         c = denC - t
         t = b * invWidth
         q = (t + 6.755399441055744e15_dp) - 6.755399441055744e15_dp
         t = q * width
         b = b - t
         t = b * width
         c = t + c
         t = denA + q
         t = t * widthSq
         den = t + c
         t = numC * invWidth
         q = (t + 6.755399441055744e15_dp) - 6.755399441055744e15_dp
         b = numB + q
         t = q * width
         c = numC - t
         t = b * invWidth
         q = (t + 6.755399441055744e15_dp) - 6.755399441055744e15_dp
         t = q * width
         b = b - t
         t = b * width
         c = t + c
         t = numA + q
         t = t * widthSq
         num = t + c
      end if
      if (den /= 0.0_dp) then
         value = (-num) / den
      else
         value = flatValue
      end if
      if (limbs == 2) then
         y = inReal(trailingIdx) * scale
         t = y * invWidth
         a = (t + 6.755399441055744e15_dp) - 6.755399441055744e15_dp
         t = a * width
         c = y - t
         denA = denA - a
         denC = denC - c
         numA = numA - (periodDouble * a)
         numC = numC - (periodDouble * c)
      else if (limbs == 3) then
         y = inReal(trailingIdx) * scale
         t = y * invWidthSq
         a = (t + 6.755399441055744e15_dp) - 6.755399441055744e15_dp
         t = a * widthSq
         q = y - t
         t = q * invWidth
         b = (t + 6.755399441055744e15_dp) - 6.755399441055744e15_dp
         t = b * width
         c = q - t
         denA = denA - a
         denB = denB - b
         denC = denC - c
         numA = numA - (periodDouble * a)
         numB = numB - (periodDouble * b)
         numC = numC - (periodDouble * c)
      end if
      outReal(outIdx) = value
      trailingIdx = trailingIdx + 1
      outIdx = outIdx + 1
      today = today + 1
   end do
   outBegIdx = startIdx
   outNBElement = outIdx
   ta_ret = TA_SUCCESS
   return
end function TA_CG

end module ta_func_cg
