!!!#################################################################################################
!!! This module contains the subroutine that calculates the Cattaneo term for the S vector.
!!! The subroutines in this module:
!!! - S_catS, This subroutine calculates the Cattaneo term for the S vector.
!!! The variables used in this module are:
!!! - S_cat, This is the Cattaneo term for the S vector.
!!! Author: Harry Mclean, Frank Davies, Steven Hepplestone
!!!#################################################################################################
module cattaneo
use inputs, only: NA, time_step, nx, ny, nz, grid
use globe_data, only: Temp_p, Temp_pp, lin_rhoc
use constants, only: real12, int12, TINY
implicit none

  real(real12), allocatable, save :: tau_lin_rhoc(:)
  integer(int12), save :: cattaneo_cache_na = -1
  logical, save :: cattaneo_cache_ready = .false.

contains

  subroutine init_cattaneo_cache()
    integer(int12) :: index, ix, iy, iz
    if (allocated(tau_lin_rhoc)) deallocate(tau_lin_rhoc)
    allocate(tau_lin_rhoc(NA))
    index = 0
    do iz = 1, nz
      do iy = 1, ny
        do ix = 1, nx
          index = index + 1
          tau_lin_rhoc(index) = grid(ix,iy,iz)%tau * lin_rhoc(index)
        end do
      end do
    end do
    cattaneo_cache_na = NA
    cattaneo_cache_ready = .true.
  end subroutine init_cattaneo_cache

  subroutine add_cattaneo_to_rhs(S)
    real(real12), dimension(NA), intent(inout) :: S
    integer(int12) :: index
    if (.not. cattaneo_cache_ready .or. cattaneo_cache_na .ne. NA) call init_cattaneo_cache()
    do index = 1, NA
      S(index) = S(index) + ( Temp_pp(index) - 2.0_real12 * Temp_p(index) ) * tau_lin_rhoc(index)
    end do
  end subroutine add_cattaneo_to_rhs

  subroutine invalidate_cattaneo_cache()
    cattaneo_cache_ready = .false.
  end subroutine invalidate_cattaneo_cache

!!!##############################################################################################
!!! This subroutine calculates the Cattaneo term for the S vector.
!!! The Cattaneo term is calculated for each grid point in the domain.
!!! Arguments:
!!! - S_cat, This is the Cattaneo term for the S vector.
!!!##############################################################################################

subroutine S_catS(s_cat)
    real(real12), dimension(NA), intent(inout) :: S_cat
    integer(int12) :: index, ix, iy, iz

    !-----------------------------------------------------------------------------------------------
    !The Cattaneo term is calculated for each grid point in the domain.
    !-----------------------------------------------------------------------------------------------
    if (cattaneo_cache_ready .and. cattaneo_cache_na .eq. NA) then
        do index = 1, NA
            S_cat(index) = ( Temp_pp(index) - 2.0_real12 * Temp_p(index) ) * tau_lin_rhoc(index)
        end do
        return
    end if
    index = 0
    do iz=1,nz
        do iy = 1, ny
            do ix = 1, nx
                index = index+1
                S_cat(index) = ( Temp_pp(index) - 2.0_real12 * Temp_p(index) ) &
                * ( grid(ix,iy,iz)%tau * lin_rhoc(index) )  

            end do
        end do
    end do
    !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
end subroutine S_catS
!!!!##############################################################################################
end module cattaneo