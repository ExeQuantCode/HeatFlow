!!!#################################################################################################
!!! Module for calculating the heat density vector for each cell in the computational grid ...
!!! ... based on different heating modes.
!!! This module contains the subroutines: 
!!!   - heater, calculates the heat source for each cell in a computational grid based on ...
!!! ... different heating modes.
!!! This module contains the variables:
!!!   - Q, the heat source for each cell in the computational grid.
!!!   - Qdens, the heat source density for each cell in the computational grid.
!!!  
!!! Author: Harry Mclean, Frank Davies, Steven Hepplestone
!!!#################################################################################################
module Heating
  use constants, only: real12, int12, pi, StefBoltz
  use globe_data, only: Temp_p, Temp_pp, Heat, heated_volume, heated_temp
  use inputs, only: nx,ny,nz, grid, NA, power_in, time_step, heated_steps, T_System, freq, ntime, &
       T_Bath, icattaneo
  use materials, only: material
  implicit none

  ! Cached list of heated cells and their static properties.  Only heated
  ! cells contribute to the source, so the hot path iterates this list rather
  ! than scanning and zeroing the full grid every timestep.
  integer(int12), save :: n_heated = 0
  integer(int12), save :: heater_cache_na = -1
  integer(int12), allocatable, save :: heated_idx(:)
  integer(int12), allocatable, save :: heated_mode(:)
  real(real12), allocatable, save :: heated_vol(:), heated_rcp(:), heated_tau(:)
  real(real12), save :: heater_total_volume = 0.0_real12
  real(real12), save :: last_heater_q_sum = 0.0_real12
  logical, save :: heater_cache_ready = .false.

contains

  subroutine init_heater_cache()
    integer(int12) :: ix, iy, iz, IA, count
    if (allocated(heated_idx)) deallocate(heated_idx)
    if (allocated(heated_mode)) deallocate(heated_mode)
    if (allocated(heated_vol)) deallocate(heated_vol)
    if (allocated(heated_rcp)) deallocate(heated_rcp)
    if (allocated(heated_tau)) deallocate(heated_tau)

    count = 0
    IA = 0
    do iz = 1, nz
      do iy = 1, ny
        do ix = 1, nx
          IA = IA + 1
          if (grid(ix,iy,iz)%iheater .gt. 0) count = count + 1
        end do
      end do
    end do
    n_heated = count
    allocate(heated_idx(count), heated_mode(count), heated_vol(count), &
             heated_rcp(count), heated_tau(count))
    heater_total_volume = 0.0_real12
    count = 0
    IA = 0
    do iz = 1, nz
      do iy = 1, ny
        do ix = 1, nx
          IA = IA + 1
          if (grid(ix,iy,iz)%iheater .gt. 0) then
            count = count + 1
            heated_idx(count) = IA
            heated_mode(count) = grid(ix,iy,iz)%iheater
            heated_vol(count) = grid(ix,iy,iz)%volume
            heated_rcp(count) = 1.0_real12 / (grid(ix,iy,iz)%rho * grid(ix,iy,iz)%heat_capacity)
            heated_tau(count) = grid(ix,iy,iz)%tau * time_step
            heater_total_volume = heater_total_volume + grid(ix,iy,iz)%volume
          end if
        end do
      end do
    end do
    heater_cache_na = NA
    heater_cache_ready = .true.
  end subroutine init_heater_cache

  subroutine invalidate_heater_cache()
    heater_cache_ready = .false.
  end subroutine invalidate_heater_cache

  logical function has_heater()
    if (.not. heater_cache_ready .or. heater_cache_na .ne. NA) call init_heater_cache()
    has_heater = (n_heated .gt. 0)
  end function has_heater

  real(real12) function heater_cell_value(mode, tau, itime, time, time_pulse, POWER) result(q)
    integer(int12), intent(in) :: mode, itime
    real(real12), intent(in) :: tau, time, time_pulse, POWER
    real(real12) :: x, x2

    q = 0.0_real12
    select case(mode)
    case(0)
      q = 0.0_real12
    case(1)
      q = POWER
    case(2)
      if (time .le. time_pulse) then
        q = POWER
      else
        q = 0.0_real12
      end if
      if (icattaneo .eq. 1) then
        if (itime .eq. 1) q = q + tau*POWER
        if (itime .eq. (heated_steps + 1)) q = q - tau*POWER
      end if
    case(3)
      x = time * 2.0_real12 * PI * freq
      x2 = time_step * 2.0_real12 * PI * freq
      q = POWER * 0.5_real12 * &
        ((x2) - sin(x + x2) * cos(x + x2) + sin(x) * cos(x)) / x2
    case(4)
      q = POWER * (sin(time * 2.0_real12 * PI * freq)**2.0_real12)
    case(5)
      q = POWER * (sin(time * 2.0_real12 * PI * freq)**2.0_real12) &
        + POWER*2.0_real12*PI*freq*tau*sin(2.0_real12*time*2.0_real12*PI*freq)
    case(6)
      if (itime == 1) then
        q = POWER
      else
        q = 0.0_real12
      end if
    case(7)
      if (mod(time, 2.0_real12 * time_pulse) .le. time_pulse) then
        q = POWER
        if (icattaneo .eq. 1) then
          if (mod(time + time_step, 2.0_real12 * time_pulse) .le. time_pulse) q = q + tau * POWER
          if (mod(time - time_step, 2.0_real12 * time_pulse) .le. time_pulse) q = q - tau * POWER
        end if
      else
        q = 0.0_real12
      end if
    case(10)
      q = POWER - (tau*(POWER))
    case(11)
      q = POWER
    case(12)
      q = POWER + (tau*(POWER))
    end select
  end function heater_cell_value

  subroutine heater_apply_to_rhs(itime, S)
    integer(int12), intent(in) :: itime
    real(real12), dimension(NA), intent(inout) :: S
    integer(int12) :: k
    real(real12) :: time, POWER, time_pulse, sum_temp, q, qdens

    if (.not. heater_cache_ready .or. heater_cache_na .ne. NA) call init_heater_cache()
    if (n_heated .le. 0) return

    POWER = power_in
    time = time_step * real(itime, real12)
    time_pulse = heated_steps * time_step
    heated_volume = heater_total_volume
    sum_temp = 0.0_real12
    last_heater_q_sum = 0.0_real12

    do k = 1, n_heated
      q = heater_cell_value(heated_mode(k), heated_tau(k), itime, time, time_pulse, POWER)
      sum_temp = sum_temp + q * heated_rcp(k)
      last_heater_q_sum = last_heater_q_sum + q
      if (heater_total_volume .gt. 0.0_real12) then
        qdens = q / heater_total_volume
        S(heated_idx(k)) = S(heated_idx(k)) - qdens
      end if
    end do
    if (heater_total_volume .gt. 0.0_real12) then
      heated_temp = sum_temp / heater_total_volume
    end if
  end subroutine heater_apply_to_rhs


!!!##############################################################################
!!! This subroutine calculates the heat source for each cell in a computational 
!!! grid based on different heating modes.
!!!##############################################################################
  subroutine heater(itime, Q, Qdens)
    integer(int12), intent(in) :: itime
    real(real12), dimension(NA), intent(out) :: Q, Qdens
    integer(int12) :: ix, iy, iz, IA ,heated_num
    real(real12) :: time, POWER, time_pulse, x, x2
    real(real12) :: rho, volume, heat_capacity, area, tau, sum_temp
    logical :: shared_power
    ! Initialize variables
    IA = 0
    Q = 0._real12
    sum_temp = 0.0_real12
    heated_temp = 0.0_real12
    POWER = power_in
    time = time_step * real(itime,real12)
    time_pulse = heated_steps  * time_step
    heated_volume=0.0_real12
    heated_num=0
    
    ! Iterate over all cells in the grid
    do iz = 1, nz
       do iy = 1, ny
          do ix = 1, nx
             IA = IA + 1
             ! get cell properties
             rho = grid(ix,iy,iz)%rho
             volume = grid(ix,iy,iz)%volume
             heat_capacity = grid(ix,iy,iz)%heat_capacity
             area = grid(ix,iy,iz)%Length(1)*grid(ix,iy,iz)%Length(2) !???
             !tau divided by time_step squared in setup.f90
             tau = grid(ix,iy,iz)%tau*(time_step) 
             ! select heater case

             select case(grid(ix,iy,iz)%iheater)

             case(0)
                !------------------------------
                ! No heating
                !------------------------------
                Q(IA) = 0.0_real12

                !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
             case(1)
                !------------------------------
                ! Constant heating
                !------------------------------
                Q(IA) = POWER
                
                !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
             case(2)
                !------------------------------
                 ! Heater on for a time period
                !------------------------------
                if ( time .le. time_pulse ) then
                   Q(IA) = POWER
                  !  print *, "Heating on"
                else
                  !  print *, "Heating off"
                   Q(IA) = 0.0_real12
                end if

               if (icattaneo .eq. 1) then
                  if (itime .eq. 1) then
                     Q(IA) = Q(IA) + tau*POWER
                     ! print *, "Turning on heater at time ", time
                  end if
                  if (itime .eq. (heated_steps + 1)) then
                     Q(IA) = Q(IA) - tau*POWER
                     ! print *, "Turning off heater at time ", time
                  end if
               end if
               

                !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
             case(3)
                !------------------------------
                ! AC oscillatory heating
                !------------------------------
                x = time * 2.0_real12 * PI * freq
                x2 = time_step * 2.0_real12 * PI * freq
                Q(IA) = POWER * 0.5_real12 * &
                  ((x2) - sin(x + x2) * cos(x + x2) + sin(x) * cos(x)) / x2
                !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
             case(4)
                !------------------------------
                ! AC oscillatory heating raw, with power correction
                !------------------------------
                Q(IA) = POWER * (sin(time * 2.0_real12 * PI * freq)**2.0_real12)
                !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
             case(5)
                !------------------------------
                ! AC oscillatory heating raw, with power correction
                !------------------------------
                Q(IA) = POWER * (sin(time * 2.0_real12 * PI * freq)**2.0_real12)&
                  +POWER*2.0_real12*PI*freq*tau*sin(2.0_real12*time*2.0_real12*PI*freq)
                !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
             case(6)
                !------------------------------
                ! Step one heating
                !------------------------------
                if (itime == 1) then
                   Q(IA) = POWER
                else
                   Q(IA) = 0.0
                end if
                !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

            case(7)
               !---------------------------------------------------------
               ! Heater on for a time period, off for a time period,
               ! then on again (square-wave heating)
               !---------------------------------------------------------

               if (mod(time, 2.0_real12 * time_pulse) .le. time_pulse) then
                  Q(IA) = POWER

                  if (icattaneo .eq. 1) then

                     ! Forward-time pulse check
                     if (mod(time + time_step, 2.0_real12 * time_pulse) .le. time_pulse) then
                        Q(IA) = Q(IA) + tau * POWER
                     end if

                     ! Backward-time pulse check
                     if (mod(time - time_step, 2.0_real12 * time_pulse) .le. time_pulse) then
                        Q(IA) = Q(IA) - tau * POWER
                     end if

                  end if

               else
                  Q(IA) = 0.0_real12
               end if
               

               case(10)
                  Q(IA) = POWER - (tau*(POWER))

               case(11)
                  Q(IA) = POWER
                  
               case(12)
                  Q(IA) = POWER + (tau*(POWER))
             end select
             !------------------------------
             ! If emissitivity is not zero, then calculate the radiative heating
             !------------------------------
               ! Q(IA) = Q(IA) - grid(ix,iy,iz)%em * grid(ix,iy,iz)%length(1)*&
               !         grid(ix,iy,iz)%length(2)*StefBoltz &
               !         * ((Temp_p(IA)**4.0_real12) - (T_Bath**4.0_real12)) 

             !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

             !------------------------------
             ! Additional PowerTerm FD
             !------------------------------
              ! Q(IA) = Q(IA) +(tau/time_step)*(Q(IA)-Q_P(IA))
            
             !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
             
             !------------------------------
             ! count heated volume
             !------------------------------
             if (grid(ix,iy,iz)%iheater .gt. 0) then
                heated_volume = heated_volume + volume
                sum_temp = sum_temp + Q(IA) * 1/(rho * heat_capacity)
                heated_num = heated_num + 1
             end if
             !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
            
          end do
       end do
    end do
    !write(*,*) ""
    !write(*,*) "==============================="
    !write(*,*) "sum(Q(:))=",sum(Q(:))
    !write(*,*) "sum(Qdens(:))=",sum(Qdens(:))
    !write(*,*) "power",power_in
    !write(*,*) "sum(Q(:))/one_cell_volume=",sum(Q(:))/grid(1,1,1)%volume
    !write(*,*) "one_cell_volume", grid(1,1,1)%volume
    !write(*,*) "heated_volume", heated_volume
    !write(*,*) "sum(Q(:))/heated_volume",sum(Q(:))/heated_volume
    !write(*,*) "sum(Qdens(:))/heated_volume",sum(Qdens(:))/heated_volume
    !write(*,*) "heated_num = ",heated_num
    !write(*,*) "==============================="
   

    ! Normalize all heat sources by the heated volume
    shared_power = .TRUE.
    if (shared_power) then
      if (heated_volume .gt. 0.0) then
         Qdens(:) = Q(:) / heated_volume
         heated_temp = sum_temp / heated_volume
      end if
    else
      Qdens(:) = Q(:) / grid(1,1,1)%volume 
    end if 
  end subroutine heater


end module Heating
