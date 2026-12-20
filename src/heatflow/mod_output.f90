!!!#################################################################################################
!!! Module outputs the results of the simulation.
!!! This module contains the subroutines:
!!! - data_write, Writes the temperature field to a file.
!!! - PlotdeltaT, Plots the difference in temperature between two time steps.
!!! - last_log, Finds the most recent log file.
!!! - final_print, Performs the prints on the final iteration.
!!! The module contains the variables:
!!! - file_prefix, The prefix of the output file.
!!! - outdir, The directory of the output file.
!!! - file_extension, The extension of the output file.
!!! - logname, The name of the log file.
!!! - CT, The temperature field at the previous time step.
!!! - Temp_cur, The temperature field at the current time step.
!!! - iounit, The unit number of the output file.
!!! - iounit_power, The unit number of the power output file.
!!! - iounit_tempdis, The unit number of the temperature distribution output file.
!!! - iounit_tempdistpd, The unit number of the temperature distribution at the previous ...
!!!   ... time step output file.
!!! - logunit, The unit number of the log file.
!!! - ix, The x index.
!!! - iy, The y index.
!!! - iz, The z index.
!!! - indexA, The index of the 3D array.
!!! - filename, The name of the output file.
!!! - form, The format of the output file.
!!! - TotalPower, The total power.
!!! - totaltime, The total time.
!!! - vol, The volume.
!!! - unit, The unit number of the output file.
!!! - DT, The difference in temperature between two time steps.
!!! - TO, The difference in temperature between two time steps.
!!! - itime, The current time step.
!!! - flag, The flag for the most recent log file.
!!! - i, The index of the most recent log file.
!!! - Temp_p, The temperature field at the current time step.
!!! - Temp_pp, The temperature field at the previous time step.
!!! - heat, The heat.
!!! - RunName, The name of the run.
!!! - TINY, The tiny value.
!!! - fields, The fields.
!!! Author: Harry Mclean, Frank Davies, Steven Hepplestone
!!!#################################################################################################
module output
  use constants, only: real12, int12, TINY, fields
  use inputs, only: nx,ny,nz, time_step, grid, NA, Check_Steady_State, ntime, WriteToTxt
  use inputs, only: Test_Run, freq, RunName, FullRestart, IVERB, write_every, CompressedOutput
  use inputs, only: start_ix, end_ix, start_iy, end_iy, start_iz, end_iz, T_decimals
  use inputs, only: output_dir, HDF5Output
  use output_hdf5, only: write_hdf5_data, finalize_hdf5
  use globe_data, only: Temp_p,Temp_pp, heat, heated_volume, logname
  implicit none

  ! Persistent output packing buffers.  The full-grid output array used to be
  ! an automatic 3-D array recreated (and filled from Temp_p) on every call,
  ! even for timesteps where no output was written.
  real(real12), allocatable, save :: Temp_cur_out(:,:,:)
  real(real12), allocatable, save :: CT_out(:,:,:)
  logical, save :: output_buffers_ready = .false.

contains

  subroutine ensure_output_buffers()
    if (.not. output_buffers_ready .or. .not. allocated(Temp_cur_out)) then
      if (allocated(Temp_cur_out)) deallocate(Temp_cur_out)
      allocate(Temp_cur_out(nx, ny, nz))
      output_buffers_ready = .true.
    end if
  end subroutine ensure_output_buffers
  subroutine data_write(itime)
    implicit none
    integer(int12), intent(in) :: itime
    integer(int12) :: ix, iy, iz, indexA
    character(len=1024) :: file_prefix, file_extension, outdir
    character(len=64) :: tform
    integer :: logunit
    logical :: needs_pack, write_now

    logunit = 20
    file_prefix = 'Temperture_'
    outdir=trim(output_dir)//'/'
    file_extension = '.out'
    write(tform,'(A,I0,A,I0,A)') '(*(F', T_decimals+10, '.', T_decimals, ',1X))'

    ! Determine whether any code path actually consumes the packed field.
    needs_pack = .false.
    if (itime .eq. 1 .and. (.not. Test_run) .and. (.not. HDF5Output)) then
       needs_pack = .true.
    end if
    write_now = (.not. Test_run) .and. (mod(itime, write_every) .eq. 0)
    if (write_now) then
       if (HDF5Output .or. CompressedOutput .or. WriteToTxt) needs_pack = .true.
    end if
    if (Check_Steady_State .and. itime .gt. 1) needs_pack = .true.

    if (needs_pack) then
       call ensure_output_buffers()
       indexA = 1
       do iz = 1, nz
          do iy = 1, ny
             do ix = 1, nx
                Temp_cur_out(ix,iy,iz) = Temp_p(indexA)
                indexA = indexA + 1
             end do
          end do
       end do
    end if

    if (itime .eq. 1) then
       if(Test_run) then
          open(unit=33,file=trim(output_dir)//'/Power.txt')
          open(unit=30, file=trim(output_dir)//'/Test.txt')
       elseif (.not. HDF5Output) then
          CALL last_log(logname,outdir)
          if (CompressedOutput) then
             open(logunit,file=logname, status='unknown', access='stream', position='append')
             write(logunit) real((itime-1)*(time_step), kind=real12)
             write(logunit) (Temp_cur_out(start_ix:end_ix, start_iy:end_iy, start_iz:end_iz))
          else
             open(logunit,file=logname)
             write(logunit,tform) real((itime-1)*(time_step)), &
                  (Temp_cur_out(start_ix:end_ix, start_iy:end_iy, start_iz:end_iz))
          end if
          close(logunit)
       end if
    end if

    !---------------------------------------
    ! write out to log file
    !---------------------------------------
    if (.not. Test_run) then
       if (mod(itime, write_every) .eq. 0) then
          if (HDF5Output) then
             write(*, *) 'Writing Temperature (HDF5) to file'
             call write_hdf5_data(itime, Temp_cur_out)
          elseif (CompressedOutput) then
             write(*, *) 'Writing Temperature (Compressed) to file'
             open(logunit,file=logname, status='unknown', access='stream', position='append')
             write(logunit) real((itime-1)*(time_step), kind=real12)
             write(logunit) (Temp_cur_out(start_ix:end_ix, start_iy:end_iy, start_iz:end_iz))
             close(logunit)
          elseif (WriteToTxt) then
             write(*, *) 'Writing Temperature difference to file'
             open(logunit,file=logname, status='old', position='append')
             write(logunit,tform) real((itime-1)*(time_step)), &
                (Temp_cur_out(start_ix:end_ix, start_iy:end_iy, start_iz:end_iz))
             close(logunit)
          end if
       end if
    end if
    !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

    !---------------------------------------
    ! Test steady state
    !---------------------------------------
    if (Check_Steady_State) then
       if (itime.gt.1) then
          write(*,*) 'Checking for steady state'
          if (.not. allocated(CT_out)) allocate(CT_out(nx, ny, nz))
          open(unit=32,file='./Tests/outputs/Temperature_Steady.txt')
          read(32,*) CT_out
          close(32)
          if (any(abs(Temp_cur_out-CT_out).gt.TINY)) then
             write(*,*) Temp_cur_out(1,1,1), CT_out(1,1,1)
             write(*,*) 'Steady state not reached'
             stop
          else
             write(*,*) 'Steady state reached, Test passed'
          end if
       end if
    end if
    !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

    !---------------------------------------
    ! final step print and closes
    !---------------------------------------
    if (itime .eq. ntime) then
       if (.not.Test_run) close(logunit)
       if (HDF5Output) call finalize_hdf5()
       CALL final_print()
       if (allocated(Temp_cur_out)) deallocate(Temp_cur_out)
       if (allocated(CT_out)) deallocate(CT_out)
       output_buffers_ready = .false.
    end if
    !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^

 end subroutine data_write
!!!########################################################################


 
!!!########################################################################
!!!To plot difference in temperature between two time_steps
!!!########################################################################
 subroutine PlotdeltaT(itime)
   real(real12) :: DT(NA)
   real(real12) :: T0(nx,ny,nz)
   integer(int12) :: ix,iy,iz,itime
   integer(int12) :: index

   DT=Temp_p-Temp_pp
   index=1
   do iz = 1, nz
      do iy = 1, ny
         do ix = 1, nx
            T0(ix,iy,iz) = DT(index)
            index = index+1
         end do
      end do
   end do
   if (itime .eq. 1) then
      open(unit=31,file=trim(output_dir)//'/DTemperature.txt')
   end if
   

   write(31,*) REAL(itime)*time_step, T0(:,1,1)
 end subroutine PlotdeltaT

!!!########################################################################
!!!
!!!########################################################################
 subroutine last_log(logname,outdir)
   character(len=1024), intent(out) :: logname
   character(len=1024), intent(in) :: outdir
   logical :: flag
   integer(int12) :: i
   
   i = 0
   flag=.true.
   do while (flag)
      if (CompressedOutput) then
         write(logname, '(A,A,I2.2,A)') trim(adjustl(outdir)) // 'output_' // &
              trim(adjustl(RunName)),'_',  i, '.bin'
      else
         write(logname, '(A,A,I2.2)') trim(adjustl(outdir)) // 'output_' // &
              trim(adjustl(RunName)),'_',  i
      endif
      inquire(file=logname, exist=flag)
      i = i+1
   end do
 end subroutine last_log
!!!########################################################################

!!!########################################################################
!!! perform the prints on final iteration
!!!########################################################################
 subroutine final_print()
   real(real12) :: TotalPower, totaltime, vol
   integer(int12) :: unit
   character(len=64) :: form
   
   if (IVERB .gt. 3) then 
      TotalPower=heat
      totaltime=real(ntime)*time_step
      vol = heated_volume 

      write(*,*) ''
   
      write(*,'(A,EN12.3)') 'Total Power is ', TotalPower*vol
      write(*,'(A,EN12.3)') 'Average Power is ', (TotalPower*vol/ntime)
      write(*,'(A,EN12.3)') 'Total Energy is ', (TotalPower*vol/ntime)*totaltime
   
   end if 

    open(newunit=unit,file=trim(output_dir)//'/TempDis.dat')
    write(form,'(A,I0,A)') '(',fields,'(ES16.8,1X))'
    write(unit,form) Temp_p(:)
    write(unit,*)
    write(unit,*)
    close(unit)
    
    open(newunit=unit,file=trim(output_dir)//'/TempDisTPD.dat')
    write(form,'(A,I0,A)') '(',fields,'(ES16.8,1X))'
    write(unit,form) Temp_pp(:)
    write(unit,*)
    write(unit,*)
    close(unit)
  end subroutine final_print
!!!########################################################################

end module output
