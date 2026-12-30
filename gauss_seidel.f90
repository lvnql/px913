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
  real(kind=real64) :: dx, dy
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
  rho = 0
  
  ! For null, we don't need to do any further setup of rho.
  ! Only a change in particle position and velocity is needed.
  if (problem=="null") then
    
    ! TODO: deal with initial particle position and velocity.
    ! REQUIRES merging with Ben's code.
    ! print *, rho
    ! pass
    do i=1,nx
      print *, rho(i,1:ny)
    end do
  end if
  
  ! For the single and double problems, we do change rho 
  ! inside the domain, using values out of the x and y arrays.
  
  if (problem=="single") then
    do i=1, nx
      do j=1, ny
        rho(i,j) = exp(-(x(i)/0.1_real64)**2 &
                       -(y(j)/0.1_real64)**2)
      end do
    end do
    
    ! TODO: check this runs the optimal way around. I can't remember which way fortran did it.
    
    ! TODO: deal with initial particle position and velocity.
    ! REQUIRES merging with Ben's code.
    
    do i=1,nx
      print *, rho(i,1:ny)
    end do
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
    
    ! TODO: deal with initial particle position and velocity.
    ! REQUIRES merging with Ben's code.
    
    do i=1,nx
      print *, rho(i,1:ny)
    end do
  end if
  end subroutine init_rho
  
  ! function update_phi(i,j)
  
end module