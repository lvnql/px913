! Deals with the Gauss Seidel side of the problem. Sets up 

module gauss_seidel
  use gs_data  ! To access nx, ny, and the initial conditions.
  use domain_tools
  ! For axes, as given and suggested in the brief.
  implicit none

  ! rho: charge density at each point in our grid
  ! phi: scalar potential at each point in our grid
  real(kind=real64), dimension(:,:), allocatable :: phi, rho
  real(kind=real64), dimension(:), allocatable :: x, y
  real(kind=real64) :: initial_x, initial_y, initial_v_x, initial_v_y, dx, dy
  ! Naming convention from Ben's code. 
  ! TODO: remove this line in main when you put this module in there.
  integer :: i,j ! used as loop counters.
  
  contains 
  
  ! Allocate the axes in x and y, and the arrays for phi/rho.
  subroutine create_arrays
  
    ! Use create_axis specifically for x and y, as suggested.
    ! This also gives us dx and dy due to how create_axis works.
    call create_axis(axis=x, nels=nx, axis_range=(/-1.0_real64,1.0_real64/), nghosts=1, delta=dx)
    
    if (.not. allocated(x)) then
      print "(a)", "Array for x-axis failed to allocate. Stopping..."
      stop
    end if
    
    call create_axis(axis=y, nels=ny, axis_range=(/-1.0_real64,1.0_real64/), nghosts=1, delta=dy)
    
    if (.not. allocated(y)) then
      print "(a)", "Array for y-axis failed to allocate. Stopping..."
      stop
    end if
    
    ! Then for rho and phi, do the normal allocation:
    allocate(rho(1:nx+1, 1:ny+1))
    if (.not. allocated(rho)) then
      print "(a)", "Array for rho failed to allocate. Stopping..."
      stop
    end if
    
    allocate(phi(1:nx+1, 1:ny+1))
    if (.not. allocated(phi)) then
      print "(a)", "Array for phi failed to allocate. Stopping..."
      stop
    end if
    
  end subroutine create_arrays
  
  ! Initialise the values of phi based off what problem was chosen.
  subroutine init_rho
  
  ! Initialise everything to 0 regardless of problem;
  ! this deals with the guard cells being 0.
  rho = 0.0_real64
  
  ! For null, we don't need to do any further setup of rho.
  ! Only a change in particle position and velocity is needed.
  ! Taken from page 8, condition A.
  if (problem=="null") then
    initial_x = 0.0_real64
    initial_y = 0.0_real64
    initial_v_x = 0.1_real64
    initial_v_y = 0.1_real64
  end if
  
  ! For the single and double problems, we do change rho 
  ! inside the domain, using values out of the x and y arrays.
  ! Taken from page 8, condition B.
  if (problem=="single") then
    do i=1, nx
      do j=1, ny
        rho(i,j) = exp(-(x(i)/0.1_real64)**2 &
                       -(y(j)/0.1_real64)**2)
      end do
    end do
    
    ! TODO: check this runs the optimal way around. I can't remember which way fortran did it.
    
    initial_x = 0.1_real64
    initial_y = 0.0_real64
    initial_v_x = 0.0_real64
    initial_v_y = 0.0_real64
    
  end if
  
  if (problem=="double") then
    do i=1, nx
      do j=1, ny
        rho(i,j) = exp(-((x(i)+0.25_real64)/0.1_real64)**2  &
                       -((y(j)+0.25_real64)/0.1_real64)**2) &
                 + exp(-((x(i)-0.75_real64)/0.2_real64)**2  &
                       -((y(j)-0.75_real64)/0.2_real64)**2)
      end do
    end do
    
    ! TODO: check this runs the optimal way around. I can't remember which way fortran did it.
    
    initial_x = 0.0_real64
    initial_y = 0.5_real64
    initial_v_x = 0.0_real64
    initial_v_y = 0.0_real64
  end if
  
  ! Check rho looks reasonable:
  ! do i=1,nx
    ! print *, rho(i,1:ny)
  ! end do
  
  ! Check the initial values are all right:
  print *, initial_x, initial_y, initial_v_x, initial_v_y
  end subroutine init_rho
  
  ! Take the iterative step specified on page 3.
  ! TODO: initialise phi to something earlier (?)
  function update_phi(i,j)
    integer, intent(in) :: i,j
    ! TODO: check this because I can never fully remember intents.
    real(kind=real64), dimension(:,:), allocatable :: update_phi
    ! TODO: check you have your array boundaries passed in right!!!
    
    update_phi(i,j) = - (  rho(i,j)                 &
                      - ( (phi(i+1,j) + phi(i-1,j)) &
                          / (dx*dx) )               &
                      - ( (phi(i,j+1) + phi(i,j-1)) &
                          / (dy*dy) )  )            &
                       / ( (2/(dx*dx)) + (2/(dy*dy)) )
  end function update_phi
  
  ! Calculates the second x deriative of phi at point i,j.
  function d_phi_2_dx(i,j)
    integer, intent(in) :: i, j
    ! TODO: check intents.
    real(kind=real64) :: d_phi_2_dx
    
    d_phi_2_dx = ( phi(i-1,j) - 2*phi(i,j) + phi(i+1,j) ) &
                / (dx*dx)
  end function d_phi_2_dx
  
  ! Calculates the second y deriative of phi at point i,j.
  function d_phi_2_dy(i,j)
    integer, intent(in) :: i, j
    ! TODO: check intents.
    real(kind=real64) :: d_phi_2_dy
    
    d_phi_2_dy = ( phi(i,j-1) - 2*phi(i,j) + phi(i,j+1) ) &
                / (dy*dy)
  end function d_phi_2_dy
  
  ! Calculates the total true error.
  ! Taken from e_tot on page 5.
  function calc_e_tot()
    real(kind=real64) :: calc_e_tot
    ! TODO: check this is the right way around
    calc_e_tot = 0
    do i=1,nx
      do j=1,ny
        calc_e_tot = calc_e_tot &
                        + abs(d_phi_2_dx(i,j) &
                            + d_phi_2_dy(i,j) - rho(i,j))
      end do
    end do
  end function calc_e_tot
  
  ! Calculates the second derivatives' RMS error.
  ! Taken from d_rms on page 5.
  ! TODO: do some warning if this is 0.
  function calc_d_rms()
    real(kind=real64) :: calc_d_rms
    ! TODO: check this is the right way around
    calc_d_rms = 0
    do i=1,nx
      do j=1,ny
        calc_d_rms = calc_d_rms + d_phi_2_dx(i,j) &
                                + d_phi_2_dy(i,j)
      end do
    end do
    calc_d_rms = sqrt(calc_d_rms/(nx*ny))
  end function calc_d_rms
  
  ! Do the iteration
  ! TODO: name this better
  ! subroutine
  
end module