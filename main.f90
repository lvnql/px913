program main
use iso_fortran_env
use gs_data
use gauss_seidel
implicit none

call take_inputs
call create_arrays
call init_rho

endprogram