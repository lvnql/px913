module gs_data
! Deals with command line input of nx, ny, and the initial problem,
! and stores these values for later use in gauss_seidel.
! Written by Lynn.
  use iso_fortran_env
  use command_line
  implicit none

  ! Variables storing command line parse success and values:
  logical :: nx_parsed, ny_parsed, problem_parsed
  logical :: nx_valid=.true., ny_valid=.true., problem_valid=.true.
  integer :: nx, ny
  character(len=30) :: problem
  ! (this is the same character limit on values as command_line takes.)

  contains 
  
  ! Deal with the relevant command line input when the program is first run:
  subroutine take_inputs
  
    ! TODO: make sure the initial condition value is actually one of the 3 asked for.
  
    ! Take in the our parameters and store if we've got them:
    call parse_args
    nx_parsed = get_arg(name = "nx", val = nx)
    ny_parsed = get_arg(name = "ny", val = ny)
    problem_parsed = get_arg(name = "problem", val = problem)

    ! If things go wrong, print out which variables are causing the issue and stop.
    if ((nx_parsed .eqv. .false.) .or. (ny_parsed .eqv. .false.) .or. (problem_parsed .eqv. .false.)) then
      print "(a)", "Not all necessary parameters were found."
      
      ! For nx:
      write(*,"(a,a)",advance='no') "nx was ", trim(parsed_or_not(nx_parsed))
      if (nx_parsed .eqv. .true.) then
        ! Check we have a valid (positive) value:
        if (nx>0) then 
          print "(a,i0,a)", " as a valid value."
        ! Notify the user if we don't:
        else
          print "(a,i0,a)", ", but ", nx, " is not a valid value for this problem."
          nx_valid=.false.
        end if
      else
        write(*,"(a)") "."
      end if
      
      ! For ny:
      write(*,"(a,a)",advance='no') "A valid value for ny was ", trim(parsed_or_not(ny_parsed))
      if (ny_parsed .eqv. .true.) then
        print "(a,i0,a)", " as ", ny, "."
      else
        print "(a)", "."
      end if
      
      ! For the initial state:
      write(*,"(a,a)",advance='no') "A valid value for the initial setup was ", trim(parsed_or_not(problem_parsed))
      if (problem_parsed .eqv. .true.) then
        print "(a,a,a)", " as ", problem, "."
      else
        print "(a)", "."
      end if
      
      ! if 
      
      print "(a)", "Stopping..."
      stop
      
    ! If things go well, print out what we got:
    else
      print "(a)", "All necessary parameters found. These were stored as:"
      print "(a,i0)", "nx = ", nx 
      print "(a,i0)", "ny = ", ny 
      print "(a,a)", "problem = ", trim(problem)
    end if
    end subroutine take_inputs
  
  ! Function that helps print readable output for if an argument was parsed or not:
  function parsed_or_not(tf)
    logical, intent(in) :: tf
    character(len=10) :: parsed_or_not
    
    if (tf .eqv. .true.) then
      parsed_or_not = "parsed"
    else 
      parsed_or_not = "not parsed"
    end if
    
  end function parsed_or_not
  
end module gs_data