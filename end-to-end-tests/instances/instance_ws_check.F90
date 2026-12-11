!>\file instance_ws_check.F90
!! Fills a workspace sized in init (allocated per instance at the start of
!! timestep_init) in timestep_init, and checks its size and contents in run.

module instance_ws_check

  use ccpp_kinds, only: kind_phys

  implicit none

  private
  public :: instance_ws_check_timestep_init, instance_ws_check_run

contains

  !! \section arg_table_instance_ws_check_timestep_init Argument Table
  !! \htmlinclude instance_ws_check_timestep_init.html
  !!
  subroutine instance_ws_check_timestep_init(instance, nw, ws, errmsg, errflg)
    integer,              intent(in)  :: instance
    integer,              intent(in)  :: nw
    real(kind=kind_phys), intent(out) :: ws(:)
    character(len=*),     intent(out) :: errmsg
    integer,              intent(out) :: errflg

    integer :: i

    call check_size('instance_ws_check_timestep_init', instance, nw, size(ws), errmsg, errflg)
    if (errflg /= 0) return
    do i = 1, nw
      ws(i) = real(10 * instance + i, kind_phys)
    end do
  end subroutine instance_ws_check_timestep_init

  !! \section arg_table_instance_ws_check_run Argument Table
  !! \htmlinclude instance_ws_check_run.html
  !!
  subroutine instance_ws_check_run(instance, nw, ws, errmsg, errflg)
    integer,              intent(in)  :: instance
    integer,              intent(in)  :: nw
    real(kind=kind_phys), intent(in)  :: ws(:)
    character(len=*),     intent(out) :: errmsg
    integer,              intent(out) :: errflg

    integer :: i

    call check_size('instance_ws_check_run', instance, nw, size(ws), errmsg, errflg)
    if (errflg /= 0) return
    do i = 1, nw
      if (abs(ws(i) - real(10 * instance + i, kind_phys)) > 1.0e-6_kind_phys) then
        write(errmsg, '(a,i0,a,i0,a,f0.3)') 'instance_ws_check_run: instance ', &
            instance, ': ws(', i, ') = ', ws(i)
        errflg = 1
        return
      end if
    end do
  end subroutine instance_ws_check_run

  subroutine check_size(caller, instance, nw, actual, errmsg, errflg)
    character(len=*), intent(in)  :: caller
    integer,          intent(in)  :: instance, nw, actual
    character(len=*), intent(out) :: errmsg
    integer,          intent(out) :: errflg

    errmsg = ''
    errflg = 0
    if (nw /= 2 + instance .or. actual /= nw) then
      write(errmsg, '(a,4(a,i0))') caller, ': instance ', instance, &
          ': nw = ', nw, ', size(ws) = ', actual, ', expected ', 2 + instance
      errflg = 1
    end if
  end subroutine check_size

end module instance_ws_check
