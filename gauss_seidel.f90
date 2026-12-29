module gauss_seidel
  use gs_data  ! To access nx, ny, and the initial conditions.
  use domain_tools ! As given and suggested in the brief.
  implicit none

  ! rho: charge density at each point in our grid
  ! phi: scalar potential at each point in our grid
  real(kind=real64), dimension(:,:), allocatable :: phi, rho
  real(kind=real64), dimension(:), allocatable :: x, y
  real(kind=real64) :: dx, dy
  integer :: i
  
  contains 
  
  ! TODO: rename this subroutine to something sensible that does not clash with the one in create_axis.
  subroutine uhhh
  ! First allocate nx points to the x axis array:
    ! allocate(x(nx+1))
    ! create_axes
  ! TODO: check whether you need to allcoate yourself and if this is correct 
    call create_axis(axis=x, nels=nx, axis_range=(/-1.0_real64,1.0_real64/), nghosts=.true., delta=dx)
    call create_axis(axis=y, nels=ny, axis_range=(/-1.0_real64,1.0_real64/), nghosts=.true., delta=dy)
  ! TODO: check if these are both allocated correctly.

    
  ! TODO: allocate phi and rho correctly:
  ! TODO: check both are allocated correctly
    allocate(phi(1:nx+1, 1:ny+1))
    allocate(rho(1:nx+1, 1:ny+1))
  end subroutine uhhh
  
  subroutine init_conds
  ! TODO: check this runs the optimal way around. I can't remember which way fortran did it.
    do i=1,nx
      do j=1, ny
      ! TODO: setup rho as per the sheet.
      end do
    end do
  end subroutine init_conds
  
  ! function update_phi(i,j)
  
end module