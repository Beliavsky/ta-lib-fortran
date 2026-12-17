!> Helpers of the tests: the test data and the comparison of the hashed results of
!> each call with TA-Lib's (test/reference.txt, written by tools/make_tests.py)
module ta_test_utils
use ta_lib, only: dp, int64, ieee_is_nan
implicit none
private
public :: n_bars, open, high, low, close, volume, real1, periods, load_data, load_reference, &
   start_result, add_output, end_result, finish_tests

integer, parameter :: n_bars = 300
real(kind=dp), save :: open(0:n_bars - 1), high(0:n_bars - 1), low(0:n_bars - 1), &
   close(0:n_bars - 1), volume(0:n_bars - 1), real1(0:n_bars - 1), periods(0:n_bars - 1)

type :: ref_entry
   character(len=64) :: name = ''
   integer(int64), allocatable :: values(:)
end type ref_entry

type(ref_entry), allocatable, save :: refs(:)
integer, save :: npass = 0, nfail = 0, nref = 0, cursor = 0
character(len=64), save :: cur_name = ''
integer(int64), allocatable, save :: cur(:)

interface add_output
   module procedure add_output_dbl, add_output_int
end interface add_output

contains

subroutine load_data()
integer :: u, i
character(len=200) :: line
open (newunit=u, file='data/test_ohlcv.csv', status='old', action='read')
read (u, '(a)') line
do i = 0, n_bars - 1
   read (u, *) open(i), high(i), low(i), close(i), volume(i), real1(i), periods(i)
end do
close (u)
end subroutine load_data

subroutine load_reference()
integer :: u, ios, n, k, nw
character(len=4096) :: line
open (newunit=u, file='test/reference.txt', status='old', action='read')
n = 0
do
   read (u, '(a)', iostat=ios) line
   if (ios /= 0) exit
   n = n + 1
end do
rewind (u)
allocate (refs(n))
do k = 1, n
   read (u, '(a)') line
   nw = count_words(line)
   allocate (refs(k)%values(nw - 1))
   read (line, *) refs(k)%name, refs(k)%values
end do
close (u)
nref = n
contains
integer function count_words(s) result(c)
character(len=*), intent(in) :: s
integer :: i
logical :: inw
c = 0
inw = .false.
do i = 1, len_trim(s)
   if (s(i:i) /= ' ') then
      if (.not. inw) c = c + 1
      inw = .true.
   else
      inw = .false.
   end if
end do
end function count_words
end subroutine load_reference

subroutine start_result(name, ret, beg, nb)
character(len=*), intent(in) :: name
integer, intent(in) :: ret, beg, nb
cur_name = name
cur = [int(ret, int64), int(beg, int64), int(nb, int64)]
end subroutine start_result

!> append the two hashes of the bits of the values (as tools/ref/make_ref.c)
subroutine add_bits(b)
integer(int64), intent(in) :: b(:)
integer(int64) :: h1, h2
integer :: i
h1 = 0
h2 = 0
do i = 1, size(b)
   h1 = ieor(ishftc(h1, 7), b(i))
   h2 = ieor(h2, ishftc(b(i), mod(i - 1, 63) + 1))
end do
cur = [cur, h1, h2]
end subroutine add_bits

subroutine add_output_dbl(x, n)
real(kind=dp), intent(in) :: x(0:)
integer, intent(in) :: n
integer(int64) :: b(max(n, 0))
integer :: i
do i = 1, n
   if (ieee_is_nan(x(i - 1))) then
      b(i) = int(z'7FF8000000000000', int64)
   else
      b(i) = transfer(x(i - 1), 0_int64)
   end if
end do
call add_bits(b)
end subroutine add_output_dbl

subroutine add_output_int(x, n)
integer, intent(in) :: x(0:)
integer, intent(in) :: n
integer(int64) :: b(max(n, 0))
integer :: i
do i = 1, n
   b(i) = int(x(i - 1), int64)
end do
call add_bits(b)
end subroutine add_output_int

!> compare the result with TA-Lib's (the references are in the order of the calls)
subroutine end_result()
cursor = cursor + 1
if (cursor > nref) then
   write (*, '(a)') 'FAIL '//trim(cur_name)//': no reference'
   nfail = nfail + 1
   return
end if
if (refs(cursor)%name /= cur_name) then
   write (*, '(a)') 'FAIL '//trim(cur_name)//': reference is '//trim(refs(cursor)%name)
   nfail = nfail + 1
   return
end if
if (size(refs(cursor)%values) /= size(cur)) then
   write (*, '(a)') 'FAIL '//trim(cur_name)//': number of outputs differs'
   nfail = nfail + 1
else if (any(refs(cursor)%values /= cur)) then
   if (any(refs(cursor)%values(1:3) /= cur(1:3))) then
      write (*, '(a,3i8,a,3i8)') 'FAIL '//trim(cur_name)//': ret, beg, nb', cur(1:3), &
         ' expected', refs(cursor)%values(1:3)
   else
      write (*, '(a)') 'FAIL '//trim(cur_name)//': output values differ'
   end if
   nfail = nfail + 1
else
   npass = npass + 1
end if
end subroutine end_result

subroutine finish_tests()
write (*, '(i0,a,i0,a)') npass, ' passed, ', nfail, ' failed'
if (cursor /= nref) write (*, '(a,i0,a,i0)') 'calls ', cursor, ' references ', nref
if (nfail > 0 .or. cursor /= nref) error stop 1
end subroutine finish_tests

end module ta_test_utils
