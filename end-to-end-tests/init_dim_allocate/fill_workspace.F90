!>\file fill_workspace.F90
!! Fills two non-allocatable suite arrays sized in init (capgen allocates
!! them at the start of timestep_init):
!!   work_ts  -- filled in timestep_init;
!!   work_run -- filled in run; also sized by a host dimension.

module fill_workspace

  use ccpp_kinds, only: kind_phys

  implicit none

  private
  public :: fill_workspace_timestep_init, fill_workspace_run

contains

  !! \section arg_table_fill_workspace_timestep_init Argument Table
  !! \htmlinclude fill_workspace_timestep_init.html
  !!
  subroutine fill_workspace_timestep_init(nw, work_ts, errmsg, errflg)
    integer,              intent(in)  :: nw
    real(kind=kind_phys), intent(out) :: work_ts(:)
    character(len=*),     intent(out) :: errmsg
    integer,              intent(out) :: errflg

    integer :: i

    errmsg = ''
    errflg = 0
    if (size(work_ts) /= nw) then
      write(errmsg, '(a,i0,a,i0)') 'fill_workspace_timestep_init: size(work_ts)=', &
          size(work_ts), ' expected ', nw
      errflg = 1
      return
    end if
    do i = 1, nw
      work_ts(i) = real(i, kind_phys)
    end do
  end subroutine fill_workspace_timestep_init

  !! \section arg_table_fill_workspace_run Argument Table
  !! \htmlinclude fill_workspace_run.html
  !!
  subroutine fill_workspace_run(nw, nlev, work_run, errmsg, errflg)
    integer,              intent(in)  :: nw
    integer,              intent(in)  :: nlev
    real(kind=kind_phys), intent(out) :: work_run(:,:)
    character(len=*),     intent(out) :: errmsg
    integer,              intent(out) :: errflg

    integer :: i, k

    errmsg = ''
    errflg = 0
    if (size(work_run, 1) /= nlev .or. size(work_run, 2) /= nw) then
      write(errmsg, '(a,2(i0,a),2(i0,a))') 'fill_workspace_run: shape ', &
          size(work_run, 1), 'x', size(work_run, 2), ' expected ', nlev, 'x', nw, ''
      errflg = 1
      return
    end if
    do i = 1, nw
      do k = 1, nlev
        work_run(k, i) = real(k * i, kind_phys)
      end do
    end do
  end subroutine fill_workspace_run

end module fill_workspace
