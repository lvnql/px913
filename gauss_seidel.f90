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
  integer :: i
  
  contains 
  
  ! Allocate the axes in x and y, and the arrays for phi/rho.
  subroutine create_arrays
  
    ! Use create_axis specifically for x and y, as suggested:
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
    
    ! print *, "dx=", dx
    ! print *, x
    ! print *, ""
    ! print *, y
    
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
  
  ! subroutine init_conds
  ! TODO: check this runs the optimal way around. I can't remember which way fortran did it.
    ! do i=1,nx
      ! do j=1, ny
      ! TODO: setup rho as per the sheet.
      ! end do
    ! end do
  ! end subroutine init_conds
  
  ! function update_phi(i,j)
  
end module