!!!#################################################################################################
!!! Module to evolve the system for one time step.
!!! The hot path constructs the RHS in place from cached boundary/heating/
!!! Cattaneo data, reuses persistent work buffers, and solves with the
!!! already-assembled linear system.
!!! Author: Harry Mclean, Frank Davies, Steven Hepplestone
!!!#################################################################################################

module evolution
  use constants, only: real12, int12, TINY
  use inputs, only: NA, icattaneo, isteady, IVERB, time_step, power_in
  use inputs, only: TempDepProp, solver_type, Check_Sparse_Full
  use inputs, only: solver_rtol, solver_maxit
  use sptype, only: I4B
  use solver, only: linbcg
  use globe_data, only: Temp_p, Temp_pp, inverse_time, heat, lin_rhoc
  use globe_data, only: acsr, ja, ia
  use heating, only: heater_apply_to_rhs, has_heater, last_heater_q_sum
  use boundary_vector, only: apply_boundary_to_rhs
  use cattaneo, only: add_cattaneo_to_rhs
  use petsc_solver, only: petsc_setup_matrix, solve_petsc_rhs, petsc_matrix_ready, petsc_last_stats

  implicit none

  private
  public :: simulate

  ! Persistent per-step work buffers (no per-timestep automatic arrays/copies
  ! of multiple full-grid vectors).
  real(real12), allocatable, save :: S_work(:)
  real(real12), allocatable, save :: x_work(:)
  logical, save :: buffers_ready = .false.

contains

  subroutine ensure_buffers()
    if (.not. buffers_ready .or. .not. allocated(S_work) .or. &
        .not. allocated(x_work) .or. size(S_work) /= NA) then
      if (allocated(S_work)) deallocate(S_work)
      if (allocated(x_work)) deallocate(x_work)
      allocate(S_work(NA), x_work(NA))
      buffers_ready = .true.
    end if
  end subroutine ensure_buffers

!!!#################################################################################################
!!! Subroutine to evolve the system for one time step.
!!! Inputs:
!!!   itime - Current time step (integer)
!!!#################################################################################################
  subroutine simulate(itime)
    integer(int12), intent(in) :: itime
    integer :: itol, itmax, NA32
    integer(I4B) :: iter
    integer :: ksp_its
    real(real12) :: err, tol, ksp_rnorm

    call ensure_buffers()

    itol = 1
    tol = solver_rtol
    itmax = int(solver_maxit)
    iter = 0
    err = 0.0_real12

    !---------------------------------------------
    ! Construct S vector directly in the work buffer
    !---------------------------------------------
    if (isteady .eq. 0) then
       S_work = -inverse_time * Temp_p * lin_rhoc
    else
       S_work = 0.0_real12
    end if

    ! Subtract heat density at heated cells (only those cells contribute)
    if (has_heater()) then
       call heater_apply_to_rhs(itime, S_work)
       if (IVERB .gt. 3) heat = heat + last_heater_q_sum
    end if

    ! Subtract boundary contributions at boundary cells only
    call apply_boundary_to_rhs(S_work)

    ! Add Cattaneo correction on the unsteady path
    if (isteady .eq. 0 .and. icattaneo .eq. 1) then
       call add_cattaneo_to_rhs(S_work)
    end if

    if (IVERB .gt. 4) then
       if (any(isnan(S_work(:)))) then
          write(0,*) "fatal error: NAN in S vector"
          stop 1
       end if
       write(*,*) "S average", sum(S_work)/size(S_work)
    end if

    !---------------------------------------------
    ! Initial guess in persistent solution buffer
    !---------------------------------------------
    x_work = Temp_p + (Temp_p - Temp_pp)
    if (any(x_work - Temp_p .lt. TINY)) x_work = x_work + TINY

    if (solver_type .eq. 'legacy') then
       ! Legacy conjugate gradient solver (matrix read from ra via globe_data)
       CALL linbcg(S_work, x_work, itol=int(itol,I4B), tol=tol, &
            itmax=int(itmax,I4B), iter=iter, err=err)
    else
       if (IVERB .gt. 4) then
          write(*,*) "========== PETSc Solver Diagnostics =========="
          write(*,*) "Time step:", itime
          write(*,*) "Initial guess x: min=", minval(x_work), " max=", maxval(x_work), &
               " avg=", sum(x_work)/size(x_work)
          write(*,*) "RHS S: min=", minval(S_work), " max=", maxval(S_work), &
               " avg=", sum(S_work)/size(S_work)
          if (allocated(acsr)) then
             write(*,*) "Matrix acsr: min=", minval(acsr), " max=", maxval(acsr), &
                  " avg=", sum(acsr)/size(acsr)
             write(*,*) "Matrix size: n=", NA, " nnz=", size(acsr)
          end if
       end if

       ! Assemble/upload the matrix only on the first step (or after the
       ! matrix has been explicitly invalidated, e.g. by a new setup).
       if (.not. petsc_matrix_ready()) then
          if (.not. allocated(acsr) .or. .not. allocated(ia) .or. .not. allocated(ja)) then
             write(0,*) 'ERROR: PETSc matrix is not ready and CSR arrays are unavailable'
             stop 1
          end if
          NA32 = int(NA, kind=kind(NA32))
          call petsc_setup_matrix(NA32, ia, ja, acsr, tol, itmax)
          ! The PETSc matrix now owns all data it needs. Release the global CSR
          ! copies unless the legacy path/debugging/check mode still needs them.
          if (TempDepProp .eq. 0 .and. .not. Check_Sparse_Full) then
             if (allocated(acsr)) deallocate(acsr)
             if (allocated(ja)) deallocate(ja)
             if (allocated(ia)) deallocate(ia)
          end if
       end if

       call solve_petsc_rhs(S_work, x_work)
       if (IVERB .gt. 2) then
          call petsc_last_stats(ksp_its, ksp_rnorm)
          write(*,'(A,I0,A,ES12.4,A,I0)') ' PDE solver: its=', ksp_its, &
               ' residual=', ksp_rnorm, ' step=', itime
       end if

       if (IVERB .gt. 4) then
          write(*,*) "Solution x after PETSc: min=", minval(x_work), " max=", maxval(x_work), &
               " avg=", sum(x_work)/size(x_work)
          write(*,*) "Temperature change: avg(x-Temp_p)=", sum(x_work-Temp_p)/size(x_work)
          write(*,*) "Max temperature change: ", maxval(abs(x_work-Temp_p))
          write(*,*) "=============================================="
       end if
    end if

    if (IVERB .gt. 4) then
       if (any(isnan(x_work(:)))) then
          write(0,*) "fatal error: NAN in x temperature vector"
          write(0,*) 'time step ', itime, "      T   ", sum(Temp_p)/size(Temp_p), err
          write(0,*) 'time step ', itime, "      x   ", sum(x_work)/size(x_work), err
          stop 1
       end if
    end if

    !------------------------------------------------------------------------------------------------
    ! Update the temperature vector
    !------------------------------------------------------------------------------------------------
    Temp_pp = Temp_p
    Temp_p = x_work

  end subroutine simulate

end module evolution
