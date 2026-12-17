!> Percentile (nearest rank) (Statistic Functions): TA-Lib's TA_PERCENTILE,
!> translated from its C source (src/ta_func/ta_PERCENTILE.c,
!> Copyright (c) 1999-2027 Mario Fortier, BSD-3-Clause) by tools/c2f.py.
module ta_func_percentile
use ta_common
use ta_defs
implicit none
private
public :: TA_PERCENTILE_Lookback, TA_PERCENTILE

contains

integer function TA_PERCENTILE_Lookback(optInTimePeriod, optInPercentile) result(ta_ret)
   integer, value :: optInTimePeriod
   real(dp), value :: optInPercentile
   ta_ret = 0
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 100
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = -1
      return
   end if
   if (optInPercentile == (-4e+37_dp)) then
      optInPercentile = 50
   else if (.not. ((optInPercentile >= 0e0_dp) .and. (optInPercentile <= 1e2_dp))) then
      ta_ret = -1
      return
   end if
   ta_ret = optInTimePeriod - 1
   return
end function TA_PERCENTILE_Lookback

integer function TA_PERCENTILE(startIdx, endIdx, inReal, optInTimePeriod, optInPercentile, outBegIdx, outNBElement, outReal)  &
   result(ta_ret)
   integer, value :: startIdx
   integer, value :: endIdx
   real(dp), intent(in) :: inReal(0:)
   integer, value :: optInTimePeriod
   real(dp), value :: optInPercentile
   integer, intent(inout) :: outBegIdx
   integer, intent(inout) :: outNBElement
   real(dp), intent(inout) :: outReal(0:)
   real(dp) :: newValue
   real(dp) :: oldValue
   real(dp) :: result
   real(dp) :: loV
   real(dp) :: hiV
   real(dp) :: last
   real(dp) :: pendNew
   real(dp) :: pendOld
   real(dp) :: held
   real(dp) :: cur
   real(dp) :: nxt
   real(dp) :: nx2
   real(dp) :: ins
   real(dp) :: in2
   real(dp) :: res
   real(dp) :: prv
   integer :: lookbackTotal
   integer :: outIdx
   integer :: i
   integer :: j
   integer :: k
   integer :: e
   integer :: nbSorted
   integer :: rank
   integer :: hiRank
   integer :: loRank
   integer :: s
   integer :: t
   integer :: w
   integer :: lo
   integer :: mid
   integer :: hi
   integer :: a
   integer :: b
   integer :: tail
   integer :: lim
   integer :: run
   integer :: dnStep
   integer :: same
   integer :: dPrev
   integer :: trend
   integer :: jh
   integer :: jl
   integer :: layout
   integer :: head
   integer :: pendPos
   integer :: pendDel
   integer :: runLen
   integer :: saving
   integer :: gain
   integer :: pp
   integer :: hiSlot
   integer :: loSlot
   integer :: pos
   integer :: del
   integer :: dp_2
   integer :: dq
   integer :: len_2
   integer :: half
   integer :: o2
   integer :: o3
   integer :: t1
   integer :: t2
   integer :: t3
   integer :: u1
   integer :: u2
   integer :: u3
   integer :: freeSlot
   integer :: maxSlot
   integer :: nextSlot
   integer :: bp
   integer :: bq
   integer :: q1
   integer :: q2
   integer :: q3
   integer :: p1
   integer :: p2
   integer :: p3
   integer :: sP_2
   integer :: sQ
   integer :: slot
   integer :: cnt
   integer :: dn
   integer :: seg
   integer :: room
   real(dp) :: local_ring(0:100 - 1)
   real(dp), allocatable :: ring(:)
   integer :: ring_Idx
   integer :: maxIdx_ring
   real(dp) :: local_sorted(0:100 - 1)
   real(dp), allocatable :: sorted(:)
   ta_ret = 0
   if (allocated(ring)) deallocate (ring)
   allocate (ring(0:(100) - 1))
   if (allocated(sorted)) deallocate (sorted)
   allocate (sorted(0:(100) - 1))
   if ((startIdx < 0) .or. (startIdx > 100000000)) then
      ta_ret = TA_OUT_OF_RANGE_START_INDEX
      return
   end if
   if (((endIdx < 0) .or. (endIdx > 100000000)) .or. (endIdx < startIdx)) then
      ta_ret = TA_OUT_OF_RANGE_END_INDEX
      return
   end if
   if (optInTimePeriod == TA_INTEGER_DEFAULT) then
      optInTimePeriod = 100
   else if ((optInTimePeriod < 2) .or. (optInTimePeriod > 10000)) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   if (optInPercentile == (-4e+37_dp)) then
      optInPercentile = 50
   else if (.not. ((optInPercentile >= 0e0_dp) .and. (optInPercentile <= 1e2_dp))) then
      ta_ret = TA_BAD_PARAM
      return
   end if
   lookbackTotal = optInTimePeriod - 1
   if (startIdx < lookbackTotal) then
      startIdx = lookbackTotal
   end if
   if (startIdx > endIdx) then
      outBegIdx = 0
      outNBElement = 0
      ta_ret = TA_SUCCESS
      return
   end if
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 411
      return
   end if
   if (optInTimePeriod > ((100))) then
      if (allocated(ring)) deallocate (ring)
      allocate (ring(0:optInTimePeriod - 1))
      if (.not. allocated(ring)) then
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(ring)) deallocate (ring)
      allocate (ring(0:(100) - 1))
   end if
   maxIdx_ring = optInTimePeriod - 1
   ring_Idx = 0
   if (optInTimePeriod < 1) then
      ta_ret = TA_INTERNAL_ERROR + 412
      return
   end if
   if (optInTimePeriod > ((100))) then
      if (allocated(sorted)) deallocate (sorted)
      allocate (sorted(0:optInTimePeriod - 1))
      if (.not. allocated(sorted)) then
         if (allocated(ring)) then
            if (allocated(ring)) deallocate (ring)
         end if
         ta_ret = TA_ALLOC_ERR
         return
      end if
   else
      if (allocated(sorted)) deallocate (sorted)
      allocate (sorted(0:(100) - 1))
   end if
   sorted(lookbackTotal) = 0.0_dp
   rank = int(c_ceil(((optInPercentile * real(optInTimePeriod, dp)) / 100.0_dp)))
   if (rank < 1) then
      rank = 1
   end if
   if (rank > optInTimePeriod) then
      rank = optInTimePeriod
   end if
   hiRank = rank - 1
   loRank = merge((hiRank - 1), 0, (hiRank > 0))
   i = startIdx - lookbackTotal
   if (lookbackTotal < 100) then
      nbSorted = 0
      do while (i < startIdx)
         newValue = inReal(i)
         j = nbSorted
         do while ((j > 0) .and. (sorted((j - 1)) > newValue))
            sorted(j) = sorted((j - 1))
            j = j - 1
         end do
         sorted(j) = newValue
         nbSorted = nbSorted + 1
         ring(ring_Idx) = newValue
         i = i + 1
         ring_Idx = ring_Idx + 1
         if (ring_Idx > maxIdx_ring) then
            ring_Idx = 0
         end if
      end do
   else
      sorted(0) = inReal(i)
      j = 1
      do while ((j < lookbackTotal) .and. (inReal(((i + j) - 1)) <= inReal((i + j))))
         sorted(j) = inReal((i + j))
         j = j + 1
      end do
      if (j < lookbackTotal) then
         s = 0
         do while (s < lookbackTotal)
            e = s + 16
            if (e > lookbackTotal) then
               e = lookbackTotal
            end if
            t = s
            do while (t < e)
               newValue = inReal((i + t))
               j = t
               do while ((j > s) .and. (sorted((j - 1)) > newValue))
                  sorted(j) = sorted((j - 1))
                  j = j - 1
               end do
               sorted(j) = newValue
               t = t + 1
            end do
            s = e
         end do
         w = 16
         do while (w < lookbackTotal)
            lo = 0
            do while (lo < lookbackTotal)
               mid = lo + w
               if (mid > lookbackTotal) then
                  mid = lookbackTotal
               end if
               hi = mid + w
               if (hi > lookbackTotal) then
                  hi = lookbackTotal
               end if
               a = lo
               b = mid
               t = lo
               if ((mid < hi) .and. (sorted((mid - 1)) > sorted(mid))) then
                  do while ((a < mid) .and. (b < hi))
                     if (sorted(b) < sorted(a)) then
                        ring(t) = sorted(b)
                        b = b + 1
                     else
                        ring(t) = sorted(a)
                        a = a + 1
                     end if
                     t = t + 1
                  end do
               end if
               do while (a < mid)
                  ring(t) = sorted(a)
                  a = a + 1
                  t = t + 1
               end do
               do while (b < hi)
                  ring(t) = sorted(b)
                  b = b + 1
                  t = t + 1
               end do
               lo = hi
            end do
            w = w + w
            if (w < lookbackTotal) then
               lo = 0
               do while (lo < lookbackTotal)
                  mid = lo + w
                  if (mid > lookbackTotal) then
                     mid = lookbackTotal
                  end if
                  hi = mid + w
                  if (hi > lookbackTotal) then
                     hi = lookbackTotal
                  end if
                  a = lo
                  b = mid
                  t = lo
                  if ((mid < hi) .and. (ring((mid - 1)) > ring(mid))) then
                     do while ((a < mid) .and. (b < hi))
                        if (ring(b) < ring(a)) then
                           sorted(t) = ring(b)
                           b = b + 1
                        else
                           sorted(t) = ring(a)
                           a = a + 1
                        end if
                        t = t + 1
                     end do
                  end if
                  do while (a < mid)
                     sorted(t) = ring(a)
                     a = a + 1
                     t = t + 1
                  end do
                  do while (b < hi)
                     sorted(t) = ring(b)
                     b = b + 1
                     t = t + 1
                  end do
                  lo = hi
               end do
               w = w + w
            else
               t = 0
               do while (t < lookbackTotal)
                  sorted(t) = ring(t)
                  t = t + 1
               end do
            end if
         end do
      end if
      t = 0
      do while (t < lookbackTotal)
         ring(t) = inReal((i + t))
         t = t + 1
      end do
      ring_Idx = lookbackTotal
      i = startIdx
   end if
   tail = lookbackTotal - mod(lookbackTotal, 2)
   lim = merge((lookbackTotal - 2), 11, (lookbackTotal > 13))
   run = -1
   dPrev = 0
   trend = 0
   last = inReal((startIdx - 1))
   layout = merge(1, 0, (lookbackTotal >= 2048))
   head = 0
   runLen = 0
   saving = 0
   pendNew = sorted(0)
   pendOld = pendNew
   pendDel = 0
   pendPos = 1
   hiV = merge(sorted(hiRank), 0.0_dp, (rank <= lookbackTotal))
   loV = merge(sorted(loRank), 0.0_dp, (rank > 1))
   outIdx = 0
   do
      newValue = inReal(i)
      result = newValue
      if (rank <= lookbackTotal) then
         result = merge(result, hiV, (result < hiV))
      end if
      if (rank > 1) then
         result = merge(loV, result, (result < loV))
      end if
      outReal(outIdx) = result
      outIdx = outIdx + 1
      ring(ring_Idx) = newValue
      ring_Idx = ring_Idx + 1
      if (ring_Idx > maxIdx_ring) then
         ring_Idx = 0
      end if
      oldValue = ring(ring_Idx)
      if (lookbackTotal < 32) then
         if (lookbackTotal == 1) then
            sorted(0) = newValue
            hiV = newValue
            loV = newValue
         else
            dnStep = merge(1, 0, (newValue < last))
            same = merge(1, 0, (dnStep == dPrev))
            run = (run + 1) * same
            dPrev = dnStep
            last = newValue
            if (run >= lim) then
               run = lim
               if (dnStep == 0) then
                  trend = 1
                  jh = ring_Idx + rank
                  if (jh >= optInTimePeriod) then
                     jh = jh - optInTimePeriod
                  end if
                  jl = merge(lookbackTotal, (jh - 1), (jh == 0))
               else
                  trend = 2
                  jh = ring_Idx + (optInTimePeriod - rank)
                  if (jh >= optInTimePeriod) then
                     jh = jh - optInTimePeriod
                  end if
                  jl = merge(0, (jh + 1), (jh == lookbackTotal))
               end if
               if (rank <= lookbackTotal) then
                  hiV = ring(jh)
               end if
               if (rank > 1) then
                  loV = ring(jl)
               end if
            else
               if (trend /= 0) then
                  if (trend == 1) then
                     j = ring_Idx
                     k = 0
                     do while (k < lookbackTotal)
                        sorted(k) = ring(j)
                        j = merge(0, (j + 1), (j == lookbackTotal))
                        k = k + 1
                     end do
                  else
                     j = (ring_Idx + lookbackTotal) - 1
                     if (j >= optInTimePeriod) then
                        j = j - optInTimePeriod
                     end if
                     k = 0
                     do while (k < lookbackTotal)
                        sorted(k) = ring(j)
                        j = merge(lookbackTotal, (j - 1), (j == 0))
                        k = k + 1
                     end do
                  end if
                  trend = 0
               end if
               sorted(lookbackTotal) = newValue
               cur = sorted(0)
               prv = merge(newValue, cur, (newValue < cur))
               k = 0
               do
                  nxt = sorted((k + 1))
                  nx2 = sorted((k + 2))
                  ins = merge(cur, nxt, (cur < oldValue))
                  in2 = merge(nxt, nx2, (nxt < oldValue))
                  res = merge(newValue, ins, (newValue < ins))
                  sorted(k) = merge(prv, res, (prv > res))
                  res = merge(newValue, in2, (newValue < in2))
                  sorted((k + 1)) = merge(ins, res, (ins > res))
                  prv = in2
                  cur = nx2
                  k = k + 2
                  if (.not. (k < tail)) exit
               end do
               sorted(tail) = merge(prv, newValue, (prv > newValue))
               if (rank <= lookbackTotal) then
                  hiV = sorted(hiRank)
               end if
               if (rank > 1) then
                  loV = sorted(loRank)
               end if
            end if
         end if
      else
         if (layout /= 0) then
            if (layout == 2) then
               if (pendDel < pendPos) then
                  do k = pendDel, (pendPos - 1) - 1
                     sorted(k) = sorted((k + 1))
                  end do
                  sorted((pendPos - 1)) = pendNew
               else
                  do k = pendDel, pendPos + 1, -1
                     sorted(k) = sorted((k - 1))
                  end do
                  sorted(pendPos) = pendNew
               end if
               layout = 1
            end if
            freeSlot = merge(lookbackTotal, (head - 1), (head == 0))
            maxSlot = merge(lookbackTotal, (freeSlot - 1), (freeSlot == 0))
            nextSlot = merge(lookbackTotal, (maxSlot - 1), (maxSlot == 0))
            if ((newValue >= sorted(maxSlot)) .and. (oldValue <= sorted(head))) then
               sorted(freeSlot) = newValue
               head = merge(0, (head + 1), (head == lookbackTotal))
            else if ((newValue < sorted(head)) .and. (oldValue > sorted(nextSlot))) then
               sorted(freeSlot) = newValue
               head = freeSlot
            else if ((saving > 0) .or. (lookbackTotal >= 2048)) then
               bp = freeSlot
               bq = bp
               len_2 = optInTimePeriod
               do while (len_2 > 2)
                  half = (len_2 + 3) / 4
                  o3 = len_2 - half
                  o2 = half + half
                  q1 = merge((bp + half), ((bp + half) - optInTimePeriod), (bp < (optInTimePeriod - half)))
                  q2 = merge((bp + o2), ((bp + o2) - optInTimePeriod), (bp < (optInTimePeriod - o2)))
                  q3 = merge((bp + o3), ((bp + o3) - optInTimePeriod), (bp < (optInTimePeriod - o3)))
                  p1 = merge((bq + half), ((bq + half) - optInTimePeriod), (bq < (optInTimePeriod - half)))
                  p2 = merge((bq + o2), ((bq + o2) - optInTimePeriod), (bq < (optInTimePeriod - o2)))
                  p3 = merge((bq + o3), ((bq + o3) - optInTimePeriod), (bq < (optInTimePeriod - o3)))
                  bp = merge(q1, bp, (sorted(q1) <= newValue))
                  bp = merge(q2, bp, (sorted(q2) <= newValue))
                  bp = merge(q3, bp, (sorted(q3) <= newValue))
                  bq = merge(p1, bq, (sorted(p1) < oldValue))
                  bq = merge(p2, bq, (sorted(p2) < oldValue))
                  bq = merge(p3, bq, (sorted(p3) < oldValue))
                  len_2 = half
               end do
               if (len_2 > 1) then
                  sP_2 = merge((bp + 1), 0, (bp < lookbackTotal))
                  sQ = merge((bq + 1), 0, (bq < lookbackTotal))
                  bp = merge(sP_2, bp, (sorted(sP_2) <= newValue))
                  bq = merge(sQ, bq, (sorted(sQ) < oldValue))
               end if
               pos = merge((bp - freeSlot), ((bp + optInTimePeriod) - freeSlot), (bp >= freeSlot))
               del = merge((bq - freeSlot), ((bq + optInTimePeriod) - freeSlot), (bq >= freeSlot))
               gain = merge(((pos - 1) - del), (del - pos), (del < pos))
               seg = lookbackTotal + ((lookbackTotal / 4) * 3)
               saving = merge((((saving + gain) + gain) - seg), 0, (((saving + gain) + gain) > seg))
               saving = merge(saving, (lookbackTotal * 16), (saving < (lookbackTotal * 16)))
               slot = head + del
               if (slot >= optInTimePeriod) then
                  slot = slot - optInTimePeriod
               end if
               if (del < pos) then
                  cnt = (pos - 1) - del
                  dn = 1
               else
                  cnt = del - pos
                  dn = 0
               end if
               if ((cnt + cnt) > lookbackTotal) then
                  cnt = lookbackTotal - cnt
                  dn = 1 - dn
                  if (dn == 1) then
                     head = freeSlot
                  else
                     head = merge(0, (head + 1), (head == lookbackTotal))
                  end if
               end if
               if (dn == 1) then
                  room = lookbackTotal - slot
                  if (cnt <= room) then
                     e = slot + cnt
                     do k = slot, e - 1
                        sorted(k) = sorted((k + 1))
                     end do
                     slot = e
                  else
                     do k = slot, lookbackTotal - 1
                        sorted(k) = sorted((k + 1))
                     end do
                     sorted(lookbackTotal) = sorted(0)
                     e = (cnt - room) - 1
                     do k = 0, e - 1
                        sorted(k) = sorted((k + 1))
                     end do
                     slot = e
                  end if
               else if (cnt <= slot) then
                  e = slot - cnt
                  do k = slot, e + 1, -1
                     sorted(k) = sorted((k - 1))
                  end do
                  slot = e
               else
                  do k = slot, 0 + 1, -1
                     sorted(k) = sorted((k - 1))
                  end do
                  sorted(0) = sorted(lookbackTotal)
                  e = lookbackTotal - ((cnt - slot) - 1)
                  do k = lookbackTotal, e + 1, -1
                     sorted(k) = sorted((k - 1))
                  end do
                  slot = e
               end if
               sorted(slot) = newValue
            else
               if (head /= 0) then
                  k = 0
                  e = head - 1
                  do while (k < e)
                     held = sorted(k)
                     sorted(k) = sorted(e)
                     sorted(e) = held
                     k = k + 1
                     e = e - 1
                  end do
                  k = head
                  e = lookbackTotal
                  do while (k < e)
                     held = sorted(k)
                     sorted(k) = sorted(e)
                     sorted(e) = held
                     k = k + 1
                     e = e - 1
                  end do
                  k = 0
                  e = lookbackTotal
                  do while (k < e)
                     held = sorted(k)
                     sorted(k) = sorted(e)
                     sorted(e) = held
                     k = k + 1
                     e = e - 1
                  end do
                  head = 0
               end if
               pendNew = sorted(0)
               pendOld = pendNew
               pendDel = 0
               pendPos = 1
               sorted(lookbackTotal) = pendNew
               layout = 0
               runLen = 0
            end if
         end if
         if (layout == 0) then
            pos = 0
            del = 0
            len_2 = optInTimePeriod
            do while (len_2 > 2)
               half = (len_2 + 3) / 4
               o3 = len_2 - half
               o2 = half + half
               t1 = pos + half
               t2 = pos + o2
               t3 = pos + o3
               u1 = del + half
               u2 = del + o2
               u3 = del + o3
               pos = merge(t1, pos, (sorted((t1 - 1)) <= newValue))
               pos = merge(t2, pos, (sorted((t2 - 1)) <= newValue))
               pos = merge(t3, pos, (sorted((t3 - 1)) <= newValue))
               del = merge(u1, del, (sorted((u1 - 1)) < oldValue))
               del = merge(u2, del, (sorted((u2 - 1)) < oldValue))
               del = merge(u3, del, (sorted((u3 - 1)) < oldValue))
               len_2 = half
            end do
            if (len_2 > 1) then
               pos = pos + merge(1, 0, (sorted(pos) <= newValue))
               del = del + merge(1, 0, (sorted(del) < oldValue))
            end if
            pos = pos + merge(1, 0, (pendNew <= newValue))
            del = del + merge(1, 0, (pendNew < oldValue))
            dp_2 = merge(1, 0, (pendOld <= newValue))
            dq = merge(1, 0, (pendOld < oldValue))
            pos = merge((pos - dp_2), 0, (pos > dp_2))
            del = merge((del - dq), 0, (del > dq))
            pos = merge(pos, lookbackTotal, (pos < lookbackTotal))
            del = merge(del, lookbackTotal, (del < lookbackTotal))
            if (pendDel < pendPos) then
               do k = pendDel, (pendPos - 1) - 1
                  sorted(k) = sorted((k + 1))
               end do
               sorted((pendPos - 1)) = pendNew
            else
               do k = pendDel, pendPos + 1, -1
                  sorted(k) = sorted((k - 1))
               end do
               sorted(pendPos) = pendNew
            end if
            sorted(lookbackTotal) = newValue
            pendPos = pos
            pendDel = del
            pendNew = newValue
            pendOld = oldValue
            runLen = merge((runLen + 1), 0, ((pos == (del + lookbackTotal)) .or. (del == ((pos + lookbackTotal) - 1))))
            if (lookbackTotal >= 300) then
               gain = merge(((pos - 1) - del), (del - pos), (del < pos))
               seg = lookbackTotal + ((lookbackTotal / 4) * 3)
               saving = merge((((saving + gain) + gain) - seg), 0, (((saving + gain) + gain) > seg))
            end if
            if ((runLen >= 4) .or. (saving > (lookbackTotal * 8))) then
               layout = 2
            end if
         end if
         if (layout /= 1) then
            pp = merge((pendPos - 1), pendPos, (pendDel < pendPos))
            hiSlot = merge((hiRank - 1), hiRank, (hiRank > pp))
            hiSlot = hiSlot + merge(1, 0, (hiSlot >= pendDel))
            hiSlot = merge(lookbackTotal, hiSlot, (hiRank == pp))
            loSlot = merge((loRank - 1), loRank, (loRank > pp))
            loSlot = loSlot + merge(1, 0, (loSlot >= pendDel))
            loSlot = merge(lookbackTotal, loSlot, (loRank == pp))
         else
            hiSlot = head + hiRank
            if (hiSlot >= optInTimePeriod) then
               hiSlot = hiSlot - optInTimePeriod
            end if
            loSlot = merge(lookbackTotal, (hiSlot - 1), (hiSlot == 0))
         end if
         if (rank <= lookbackTotal) then
            hiV = sorted(hiSlot)
         end if
         if (rank > 1) then
            loV = sorted(loSlot)
         end if
      end if
      i = i + 1
      if (.not. (i <= endIdx)) exit
   end do
   outNBElement = outIdx
   outBegIdx = startIdx
   if (allocated(ring)) then
      if (allocated(ring)) deallocate (ring)
      if (allocated(ring)) deallocate (ring)
      allocate (ring(0:(100) - 1))
   end if
   if (allocated(sorted)) then
      if (allocated(sorted)) deallocate (sorted)
      if (allocated(sorted)) deallocate (sorted)
      allocate (sorted(0:(100) - 1))
   end if
   ta_ret = TA_SUCCESS
   return
end function TA_PERCENTILE

end module ta_func_percentile
