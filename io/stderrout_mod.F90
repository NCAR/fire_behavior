  module stderrout_mod

    use, intrinsic :: iso_fortran_env, only : ERROR_UNIT, OUTPUT_UNIT

    implicit none

    private

    public :: Print_message, Stop_simulation

  contains

    subroutine Print_message (msg)

      implicit none

      character (len = *), intent (in) :: msg


      write (OUTPUT_UNIT, *) trim (msg)

    end subroutine Print_message

    !#---------------
    ! Supply report_comm only for a collective failure after all ranks
    ! have completed any required diagnostic I/O. Other errors may be local.
    subroutine Stop_simulation (msg, report_comm)

#ifdef DM_PARALLEL
      use mpi
#endif

      implicit none

      character (len = *), intent (in) :: msg
      integer, intent (in), optional :: report_comm

      integer :: ierr, rank

      rank = 0
#ifdef DM_PARALLEL
      if (present (report_comm)) call MPI_Comm_rank (report_comm, rank, ierr)
#endif
      if (rank == 0) then
        write (ERROR_UNIT, *) 'STOP:' // trim (msg)
        flush (ERROR_UNIT)
      end if
#ifdef DM_PARALLEL
      ! Let the reporting rank flush the message before any peer aborts.
      if (present (report_comm)) call MPI_Barrier (report_comm, ierr)
      call mpi_abort (MPI_COMM_WORLD, 1, ierr)
      call mpi_finalize (ierr)
#else
      stop
#endif

    end subroutine Stop_simulation

  end module stderrout_mod
