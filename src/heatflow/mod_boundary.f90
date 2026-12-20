!!!#################################################################################################
!!! This module contains the subroutine that calculates the Boundary term for the S vector.
!!! The module contains the following subroutines:
!!! - boundary, The boundary subroutine calculates the boundary term for the S vector.
!!! The variables in this module are:
!!! - B, The boundary term for the S vector.
!!! - kappa, The thermal conductivity of the material.
!!! - I, The index of the grid point.
!!! - ix, iy, iz, The indices of the grid point in the x, y, and z directions.
!!! Author: Harry Mclean, Frank Davies, Steven Hepplestone
!!!#################################################################################################
module boundary_vector
  use constants, only: real12, int12, TINY
  use inputs, only: NA,nx,ny,nz, grid, kappaBoundx1, kappaBoundy1, kappaBoundz1
  use inputs, only: kappaBoundNx, kappaBoundNy, kappaBoundNz, BR
  use inputs, only: Periodicx, Periodicy, Periodicz
  use inputs, only: T_Bathx1, T_Bathx2, T_Bathy1, T_Bathy2, T_Bathz1, T_Bathz2, T_BathCG
  use inputs, only: CG_x_m, CG_x_p, CG_y_m, CG_y_p, CG_z_m, CG_z_p
  use globe_data, only: Temp_p
  implicit none

  ! Sparse cache of time-independent boundary contributions.
  ! Only boundary faces contribute, so storing O(surface area) entries instead
  ! of a dense NA vector saves memory and avoids a full-grid scan every step.
  integer(int12), allocatable, save :: boundary_idx(:)
  real(real12), allocatable, save :: boundary_val(:)
  integer, save :: boundary_nentries = 0
  integer(int12), save :: boundary_cache_na = -1
  logical, save :: boundary_cache_ready = .false.

contains

  !!!###############################################################################################
  !!! Append one (index, value) contribution to the sparse boundary cache
  !!!###############################################################################################
  subroutine append_boundary_entry(idx, val)
    integer(int12), intent(in) :: idx
    real(real12), intent(in) :: val
    integer(int12), allocatable :: tmp_idx(:)
    real(real12), allocatable :: tmp_val(:)
    integer :: new_size

    if (.not. allocated(boundary_idx)) then
      allocate(boundary_idx(1024), boundary_val(1024))
      boundary_nentries = 0
    else if (boundary_nentries .ge. size(boundary_idx)) then
      new_size = max(1024, 2*size(boundary_idx))
      allocate(tmp_idx(new_size), tmp_val(new_size))
      tmp_idx(1:boundary_nentries) = boundary_idx(1:boundary_nentries)
      tmp_val(1:boundary_nentries) = boundary_val(1:boundary_nentries)
      call move_alloc(tmp_idx, boundary_idx)
      call move_alloc(tmp_val, boundary_val)
    end if
    boundary_nentries = boundary_nentries + 1
    boundary_idx(boundary_nentries) = idx
    boundary_val(boundary_nentries) = val
  end subroutine append_boundary_entry

  !!!###############################################################################################
  !!! Build the sparse boundary cache once after material properties are set
  !!!###############################################################################################
  subroutine init_boundary_cache()
    real(real12) :: kappa, kappaHarm, val
    integer(int12) :: I, ix, iy, iz
    real(real12) :: x1_power_dens, xn_power_dens, y1_power_dens, yn_power_dens, &
        z1_power_dens, zn_power_dens
    real(real12) :: x1_edge_vol, xn_edge_vol, y1_edge_vol, yn_edge_vol, &
        z1_edge_vol, zn_edge_vol
    logical :: on_boundary

    if (allocated(boundary_idx)) deallocate(boundary_idx)
    if (allocated(boundary_val)) deallocate(boundary_val)
    boundary_nentries = 0
    boundary_cache_na = NA
    boundary_cache_ready = .true.

    x1_power_dens = 0.0_real12; xn_power_dens = 0.0_real12
    y1_power_dens = 0.0_real12; yn_power_dens = 0.0_real12
    z1_power_dens = 0.0_real12; zn_power_dens = 0.0_real12

    if (CG_z_m) then
        z1_edge_vol = grid(1,1,1)%volume * real(nx,real12) * real(ny,real12)
        z1_power_dens = T_BathCG / z1_edge_vol
    end if
    if (CG_z_p) then
        zn_edge_vol = grid(1,1,nz)%volume * real(nx,real12) * real(ny,real12)
        zn_power_dens = T_BathCG / zn_edge_vol
    end if
    if (CG_y_m) then
        y1_edge_vol = grid(1,1,1)%volume * real(nx,real12) * real(nz,real12)
        y1_power_dens = T_BathCG / y1_edge_vol
    end if
    if (CG_y_p) then
        yn_edge_vol = grid(1,ny,1)%volume * real(nx,real12) * real(nz,real12)
        yn_power_dens = T_BathCG / yn_edge_vol
    end if
    if (CG_x_m) then
        x1_edge_vol = grid(1,1,1)%volume * real(ny,real12) * real(nz,real12)
        x1_power_dens = T_BathCG / x1_edge_vol
    end if
    if (CG_x_p) then
        xn_edge_vol = grid(nx,1,1)%volume * real(ny,real12) * real(nz,real12)
        xn_power_dens = T_BathCG / xn_edge_vol
    end if

    I = 0
    do iz = 1, nz
        do iy = 1, ny
            do ix = 1, nx
                I = I + 1
                on_boundary = .false.
                if (.not. Periodicx) then
                    if (ix .eq. 1 .or. ix .eq. nx) on_boundary = .true.
                end if
                if (.not. Periodicy) then
                    if (iy .eq. 1 .or. iy .eq. ny) on_boundary = .true.
                end if
                if (.not. Periodicz) then
                    if (iz .eq. 1 .or. iz .eq. nz) on_boundary = .true.
                end if
                if (.not. on_boundary) cycle

                val = 0.0_real12
                kappa = grid(ix, iy, iz)%kappa

                if (.not. Periodicx) then
                    if (ix .eq. 1) then
                        if (CG_x_m) then
                            val = x1_power_dens
                        else
                            kappaHarm = (2*kappa*kappaBoundx1/(kappa+kappaBoundx1)) / &
                            (grid(ix, iy, iz)%Length(1)**2)
                            if (kappa .ne. kappaBoundx1) kappaHarm = kappaHarm*BR
                            val = val + (kappaHarm) * T_Bathx1
                        end if
                    end if
                    if (ix .eq. nx) then
                        if (CG_x_p) then
                            val = xn_power_dens
                        else
                            kappaHarm = (2*kappa*kappaBoundNx/(kappa+kappaBoundNx)) / &
                            (grid(ix, iy, iz)%Length(1)**2)
                            if (kappa .ne. kappaBoundNx) kappaHarm = kappaHarm*BR
                            val = val + (kappaHarm) * T_Bathx2
                        end if
                    end if
                end if

                if (.not. Periodicy) then
                    if (iy .eq. 1) then
                        if (CG_y_m) then
                            val = y1_power_dens
                        else
                            kappaHarm = (2*kappa*kappaBoundy1/(kappa+kappaBoundy1)) / &
                            (grid(ix, iy, iz)%Length(2)**2)
                            if (kappa .ne. kappaBoundy1) kappaHarm = kappaHarm*BR
                            val = val + (kappaHarm) * T_Bathy1
                        end if
                    end if
                    if (iy .eq. ny) then
                        if (CG_y_p) then
                            val = yn_power_dens
                        else
                            kappaHarm = (2*kappa*kappaBoundNy/(kappa+kappaBoundNy)) / &
                            (grid(ix, iy, iz)%Length(2)**2)
                            if (kappa .ne. kappaBoundNy) kappaHarm = kappaHarm*BR
                            val = val + (kappaHarm) * T_Bathy2
                        end if
                    end if
                end if

                if (.not. Periodicz) then
                    if (iz .eq. 1) then
                        if (CG_z_m) then
                            val = z1_power_dens
                        else
                            kappaHarm = (2*kappa*kappaBoundz1/(kappa+kappaBoundz1)) / &
                            (grid(ix, iy, iz)%Length(3)**2)
                            if (kappa .ne. kappaBoundz1) kappaHarm = kappaHarm*BR
                            val = val + (kappaHarm) * T_Bathz1
                        end if
                    end if
                    if (iz .eq. nz) then
                        if (CG_z_p) then
                            val = zn_power_dens
                        else
                            kappaHarm = (2*kappa*kappaBoundNz/(kappa+kappaBoundNz)) / &
                            (grid(ix, iy, iz)%Length(3)**2)
                            if (kappa .ne. kappaBoundNz) kappaHarm = kappaHarm*BR
                            val = val + (kappaHarm) * T_Bathz2
                        end if
                    end if
                end if

                if (val .ne. 0.0_real12) call append_boundary_entry(I, val)
            end do
        end do
    end do
  end subroutine init_boundary_cache

  !!!###############################################################################################
  !!! Subtract cached boundary terms from the RHS vector
  !!!###############################################################################################
  subroutine apply_boundary_to_rhs(S)
    real(real12), dimension(NA), intent(inout) :: S
    integer :: k

    if (.not. boundary_cache_ready .or. boundary_cache_na .ne. NA) call init_boundary_cache()
    do k = 1, boundary_nentries
        S(boundary_idx(k)) = S(boundary_idx(k)) - boundary_val(k)
    end do
  end subroutine apply_boundary_to_rhs

  subroutine invalidate_boundary_cache()
    boundary_cache_ready = .false.
  end subroutine invalidate_boundary_cache

  !!!###############################################################################################
  subroutine boundary(B)
    real(real12), dimension(NA), intent(out) :: B
    real(real12) :: kappa, temp, kappaHarm
    integer(int12) :: I,ix,iy,iz
    real(real12) :: x1_power_dens, xn_power_dens, y1_power_dens, yn_power_dens, &
        z1_power_dens, zn_power_dens
    real(real12) :: x1_edge_vol, xn_edge_vol, y1_edge_vol, yn_edge_vol, &
        z1_edge_vol, zn_edge_vol


    !Bound term has a correction for the ix,iy,iz edges of our grid (first vector) ...
    !...and this can be both edges (second vector)
    !for example, the ix-axis has a left and right boundary,
    !these correspond to  Bound_Term(1,1) and Bound_Term(1,2)
    
    !-----------------------------------------------------------------------
    ! This is the boundary von nuemann power density
    !-----------------------------------------------------------------------
    ! This assumes all cells are the same size
    if (CG_z_m) then
        z1_edge_vol = grid(1,1,1)%volume * real(nx,real12) * real(ny,real12)
        z1_power_dens = T_BathCG / z1_edge_vol
    end if
    if (CG_z_p) then
        zn_edge_vol = grid(1,1,nz)%volume * real(nx,real12) * real(ny,real12)
        zn_power_dens = T_BathCG / zn_edge_vol
    end if
    if (CG_y_m) then
        y1_edge_vol = grid(1,1,1)%volume * real(nx,real12) * real(nz,real12)
        y1_power_dens = T_BathCG / y1_edge_vol
    end if
    if (CG_y_p) then
        yn_edge_vol = grid(1,ny,1)%volume * real(nx,real12) * real(nz,real12)
        yn_power_dens = T_BathCG / yn_edge_vol
    end if
    if (CG_x_m) then
        x1_edge_vol = grid(1,1,1)%volume * real(ny,real12) * real(nz,real12)
        x1_power_dens = T_BathCG / x1_edge_vol
    end if
    if (CG_x_p) then
        xn_edge_vol = grid(nx,1,1)%volume * real(ny,real12) * real(nz,real12)
        xn_power_dens = T_BathCG / xn_edge_vol
    end if
    !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

    !-----------------------------------------------------------------------------------------------
    !The boundary term is calculated for each grid point in the domain.
    !-----------------------------------------------------------------------------------------------
    B = 0.0_real12
    I = 0
    do iz = 1, nz
        do iy = 1, ny
            do ix = 1, nx
                I = I + 1
                kappa = grid(ix, iy, iz)%kappa
    
                if (.not. Periodicx) then
                    if (ix .eq. 1) then
                        if (CG_x_m) then
                            B(I) = x1_power_dens
                        else
                            kappaHarm = (2*kappa*kappaBoundx1/(kappa+kappaBoundx1)) / &
                            (grid(ix, iy, iz)%Length(1)**2)
                            if (kappa .ne. kappaBoundx1) kappaHarm = kappaHarm*BR
                            B(I) = B(I) + (kappaHarm) * T_Bathx1
                        end if
                    end if
                    if (ix .eq. nx) then
                        if (CG_x_p) then
                            B(I) = xn_power_dens
                        else
                            kappaHarm = (2*kappa*kappaBoundNx/(kappa+kappaBoundNx)) / &
                            (grid(ix, iy, iz)%Length(1)**2)
                            if (kappa .ne. kappaBoundNx) kappaHarm = kappaHarm*BR
                            B(I) = B(I) + (kappaHarm) * T_Bathx2
                        end if
                    end if
                end if
    
                if (.not. Periodicy) then
                    if (iy .eq. 1) then
                        if (CG_y_m) then
                            B(I) = y1_power_dens
                        else
                            kappaHarm = (2*kappa*kappaBoundy1/(kappa+kappaBoundy1)) / &
                            (grid(ix, iy, iz)%Length(2)**2)
                            if (kappa .ne. kappaBoundy1) kappaHarm = kappaHarm*BR
                            B(I) = B(I) + (kappaHarm) * T_Bathy1
                        end if
                    end if
                    if (iy .eq. ny) then
                        if (CG_y_p) then
                            B(I) = yn_power_dens
                        else
                            kappaHarm = (2*kappa*kappaBoundNy/(kappa+kappaBoundNy)) / &
                            (grid(ix, iy, iz)%Length(2)**2)
                            if (kappa .ne. kappaBoundNy) kappaHarm = kappaHarm*BR
                            B(I) = B(I) + (kappaHarm) * T_Bathy2
                        end if
                    end if
                end if
    
                if (.not. Periodicz) then
                    if (iz .eq. 1) then
                        if (CG_z_m) then
                            B(I) = z1_power_dens
                        else
                            kappaHarm = (2*kappa*kappaBoundz1/(kappa+kappaBoundz1)) / &
                            (grid(ix, iy, iz)%Length(3)**2)
                            if (kappa .ne. kappaBoundz1) kappaHarm = kappaHarm*BR
                            B(I) = B(I) + (kappaHarm) * T_Bathz1
                        end if
                    end if
                    if (iz .eq. nz) then
                        if (CG_z_p) then
                            B(I) = zn_power_dens
                        else
                            kappaHarm = (2*kappa*kappaBoundNz/(kappa+kappaBoundNz)) / &
                            (grid(ix, iy, iz)%Length(3)**2)
                            if (kappa .ne. kappaBoundNz) kappaHarm = kappaHarm*BR
                            B(I) = B(I) + (kappaHarm) * T_Bathz2
                        end if
                    end if
                end if
            
            end do
        end do
    end do
    !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  end subroutine boundary
  !!!###############################################################################################



  !!!###############################################################################################
  !!! This function calculates the boundary temperature required to keep a constant gradient ...
  !!! ... across the boundary.
  !!!###############################################################################################
  function constantboundarytempgrad(I) result(temp)
    implicit none
    integer(int12), intent(in) :: I
    real(real12) :: temp

    !temp = Temp_p(I)/T_BathCG
    temp = Temp_p(I) + T_BathCG
    ! Dont we need to add T_BathCG to Temp_p(I)???

    ! y=mx+c m is the gradient T_BathCG
    ! x in our cell position x=N is the boundary x=N+1 is the ghost cell beyond the boundary
    ! Y is our temperature at cell x 
    ! so Y_N = T_BathCG * x_N + c
    ! and Y_N+1 = T_BathCG * x_N+1 + c
    ! c = Y_N - T_BathCG * x_N 
    ! Y_N+1 = T_BathCG * x_N+1 - T_BathCG * x_N +Y_N
    ! Y_N+1 = T_BathCG * (x_N+1 - x_N) + Y_N
    ! x_N+1 - x_N is unity since we bundle distance into kappa
    ! so Y_N+1 = T_BathCG + Y_N
    ! so we need to add T_BathCG to the temperature at the boundary 
  end function constantboundarytempgrad
  !!!###############################################################################################

end module boundary_vector
