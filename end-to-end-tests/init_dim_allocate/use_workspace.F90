!>\file use_workspace.F90
!! Second-group consumer of both lazy arrays: checksums in run, shape
!! check in final.

module use_workspace

  use ccpp_kinds, only: kind_phys

  implicit none

  private
  public :: use_workspace_run, use_workspace_final

contains

  !! \section arg_table_use_workspace_run Argument Table
  !! \htmlinclude use_workspace_run.html
  !!
  subroutine use_workspace_run(work_ts, work_run, ts_sum, run_sum, errmsg, errflg)
    real(kind=kind_phys), intent(in)  :: work_ts(:)
    real(kind=kind_phys), intent(in)  :: work_run(:,:)
    real(kind=kind_phys), intent(out) :: ts_sum
    real(kind=kind_phys), intent(out) :: run_sum
    character(len=*),     intent(out) :: errmsg
    integer,              intent(out) :: errflg

    errmsg = ''
    errflg = 0
    ts_sum = sum(work_ts)
    run_sum = sum(work_run)
  end subroutine use_workspace_run

  !! \section arg_table_use_workspace_final Argument Table
  !! \htmlinclude use_workspace_final.html
  !!
  subroutine use_workspace_final(nw, nlev, work_run, errmsg, errflg)
    integer,              intent(in)  :: nw
    integer,              intent(in)  :: nlev
    real(kind=kind_phys), intent(in)  :: work_run(:,:)
    character(len=*),     intent(out) :: errmsg
    integer,              intent(out) :: errflg

    errmsg = ''
    errflg = 0
    if (size(work_run, 1) /= nlev .or. size(work_run, 2) /= nw) then
      write(errmsg, '(a,2(i0,a),2(i0,a))') 'use_workspace_final: shape ', &
          size(work_run, 1), 'x', size(work_run, 2), ' expected ', nlev, 'x', nw, ''
      errflg = 1
    end if
  end subroutine use_workspace_final

end module use_workspace
