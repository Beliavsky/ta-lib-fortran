!> ta-lib-fortran compared with TA-Lib's C library: every function in the scenarios of
!> tools/make_tests.py, bit for bit
program test_ta
use ta_test_utils
use ta_calls
implicit none
call load_data()
call load_reference()
call run_all_calls()
call finish_tests()
end program test_ta
