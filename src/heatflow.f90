!!!#################################################################################################
!!! This is the main program for HeatFlow
!!! Author: Harry Mclean, Frank Davies, Steven Hepplestone.
!!!#################################################################################################
!!!The program defines variables for timing the execution of the simulation ...
!!!...(cpustart, cpuend, cpustart2) and variables for controlling the simulation...
!!!... (itime, newunit, unit).
!!!The code reads input parameters from files using the read_all_files subroutine.
!!!It sets global variables and arrays using the set_global_variables subroutine.
!!!The program runs an initial evolution step using the initial_evolve subroutine.
!!!It enters a loop that runs the simulation for a specified number of time steps (ntime).
!!!Inside the loop, it checks the verbosity level (iverb) and prints progress...
!!!... information to the console.
!!!It calls the evolve subroutine to perform the time evolution of the system.
!!!It calls the data_write and file_print subroutine to write and show the results.
!!!After the loop, it calculates and prints the total execution time.
!!!Finally, it outputs a message indicating that the simulation is complete.
!!!#################################################################################################
!!!verboisity 0 - no feedback, 1 user needs details, 2, developer needs details, 3 everything
!!!#################################################################################################
program HEATFLOW_V0_3
  
  use constants, only: real12, int12
  use constructions, only: heatblock
  use output, only: data_write, final_print
  use inputs, only: read_all_files, read_cli_dirs, iverb, ntime, LPercentage
  use inputs, only: IVERB, solver_type
  use evolution, only: simulate
  use setup, only: set_global_variables
  use INITIAL, only: initial_evolve
   use petsc_solver, only: petsc_init, petsc_finalize, petsc_is_root, petsc_available
   use petsc_solver, only: petsc_gpu_available

  implicit none
   real(real12) :: cpustart, cpuend, cpustart2, cpustart_sim, progress
   integer(int12) :: itime

   !-------------------------------------------------------------!
   ! Initialize PETSc FIRST (before any other operations)       !
   !-------------------------------------------------------------!
   CALL petsc_init()
   !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^!

   !-------------------------------------------------------------!
   ! calculate the time to run full simulation                   !
   !-------------------------------------------------------------!
   CALL cpu_time(cpustart)                                         
   !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^!

   ! give feedback to user that code has begun
   if (petsc_is_root()) write(*,*) 'Setup initialising'
   
   !-------------------------------------------------------------!
   ! Parse the command line for -i/-o directory options          !
   !-------------------------------------------------------------!
   CALL read_cli_dirs()

   !-------------------------------------------------------------!
   ! Read parameters from input file and set global variables ...!
   ! ... and arrays                                              !
   !-------------------------------------------------------------!
   CALL read_all_files()                                         

   !-------------------------------------------------------------!
   ! Check the selected solver is available in this build        !
   !-------------------------------------------------------------!
   if (len_trim(solver_type) > 4) then
      if ((solver_type(len_trim(solver_type)-3:len_trim(solver_type)) == '_gpu') &
          .and. (.not. petsc_gpu_available())) then
         if (petsc_is_root()) then
            write(6,*) 'Error: solver = "', trim(solver_type), '" requires a GPU-enabled build.'
            write(6,*) '       Rebuild with: make gpu   (or: make GPU=1)'
            write(6,*) '       and run bin/HeatFlow-gpu, or select a CPU solver.'
         end if
         stop 1
      end if
   end if

   if ((solver_type .ne. 'legacy') .and. (.not. petsc_available())) then
      if (petsc_is_root()) then
         write(6,*) 'Error: solver = "', trim(solver_type), '" requires PETSc,'
         write(6,*) '       but this binary was compiled without PETSc.'
         write(6,*) '       Set solver = legacy or rebuild with PETSc available.'
      end if
      stop 1
   end if
   !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^!
   
   CALL cpu_time(cpustart2)                                      
   CALL set_global_variables() 
   CALL cpu_time(cpuend)
   if (IVERB.ge.1) write(*,'(A,F12.6)') &
   ' time to complete set_global_variables=', cpuend-cpustart2   

 
   !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^!


   ! give feedback to user that main simulation is begining
   if (petsc_is_root()) write(*,*) 'Setup complete, running simulation'

   !-------------------------------------------------------------!
   ! run simulation for 'ntime' time steps                       !
   !-------------------------------------------------------------!

   CALL cpu_time(cpustart_sim)
   do itime=1,ntime 

      if (petsc_is_root() .and. iverb.eq.0) then
         if (Lpercentage) then 
            progress = real(itime)/real(ntime)*100.0
            write(*,'(A,A,F12.4,A)', advance = 'no') achar(13)&
            , 'Evolving system, timestep = ', progress, '%'
         end if 
         if ((mod(itime,10000) .eq.0) .and. (.not.Lpercentage)) &
            write(*,'(A,A,I12)', advance = 'no') achar(13), 'Evolving system, timestep = ', itime
      end if                                                     

      ! CALL initial_evolve to set systems initial Temperature conditions      
      if (itime .eq. 1) CALL initial_evolve                      
      
      ! run the time evolution  
      CALL simulate(itime)

                                                
                             
      ! Write results                           
      if (petsc_is_root()) CALL data_write(itime)
                                                                 
   end do  
   CALL cpu_time(cpustart2)
   if (petsc_is_root() .and. IVERB.ge.1) write(*,'(A,F12.6)') &
   ' time to complete simulation=', cpustart2-cpustart_sim
   CALL petsc_finalize()
                                                      
   !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^!

   !-------------------------------------------------------------!
   ! calculate end time and print to user                        !
   !-------------------------------------------------------------!
   CALL cpu_time(cpuend)
   if (petsc_is_root()) write(*,'(A,F12.6)') ' time=', cpuend-cpustart
   !^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^!

   ! give feedback to user that code has ended
   if (petsc_is_root()) write(*,*) 'all done'

end program HEATFLOW_V0_3


  
