! Deals with command line input of nx, ny, and the initial problem,
! and stores these values for later use in gauss_seidel.
! Written by Lynn.
module gs_data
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
    
    ! Take in our parameters and store if we've got them:
    call parse_args
    nx_parsed = get_arg(name = "nx", val = nx)
    ny_parsed = get_arg(name = "ny", val = ny)
    problem_parsed = get_arg(name = "problem", val = problem)

    ! Print whether all three parses succeeded, as well as if they were valid:

    ! For nx:
    write(*,"(a,a)",advance='no') "nx was ", trim(parsed_or_not(nx_parsed))
    
    ! Check if our value is valid (positive) if we got it:
    if (nx_parsed .eqv. .true.) then
      if (nx>0) then 
        print "(a,i0,a)", " as a valid value, ", nx, "."
      else
        print "(a,i0,a)", ", but ", nx, " is not a valid value for the grid size."
        nx_valid=.false.
      end if
      
    else
      write(*,"(a)") "."
    end if
      
    ! For ny:
    write(*,"(a,a)",advance='no') "ny was ", trim(parsed_or_not(ny_parsed))
    
    ! Check if our value is valid (positive) if we got it:
    if (ny_parsed .eqv. .true.) then
      if (ny>0) then 
        print "(a,i0,a)", " as a valid value, ", ny, "."
      else
        print "(a,i0,a)", ", but ", ny, " is not a valid value for the grid size."
        ny_valid=.false.
      end if
      
    else
      print "(a)", "."
    end if
      
    ! For the initial state:
    write(*,"(a,a)",advance='no') "The initial setup was ", trim(parsed_or_not(problem_parsed))
    
    ! Check if our value is one of the three we want:
    if (problem_parsed .eqv. .true.) then
      if ((problem=="null") .or. (problem=="single") .or. (problem=="double")) then
        print "(a,a,a)", " as the ", trim(problem), " one."
      else
        print "(a,a,a)", ", but ", trim(problem), " is not an recognised initial state."
        problem_valid = .false.
      end if
      
    else
      print "(a)", "."
    end if
      
    ! Print out the overall summary of if we're okay to continue or not:
      if ((nx_parsed .eqv. .true.) .and. (ny_parsed .eqv. .true.) .and. (problem_parsed .eqv. .true.) .and. &
          (nx_valid .eqv. .true.)  .and. (ny_valid .eqv. .true.)  .and. (problem_valid .eqv. .true.)) then
        print "(a)", "All necessary parameters found and valid."
      else
        print "(a)", "At least one input was not parsed or is invalid. Stopping..."
        stop
      end if
    end subroutine take_inputs
  
  ! Function that helps print readable output ('parsed' or 'not parsed')
  ! for if an argument was parsed or not:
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