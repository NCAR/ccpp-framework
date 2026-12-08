!>\file use_workspace.F90
!! Second-group consumer of both lazy arrays.

module use_workspace

  use ccpp_kinds, only: kind_phys

  implicit none

  private
  public :: use_workspace_run

contains

  !! \section arg_table_use_workspace_run Argument Table
  !! \htmlinclude use_workspace_run.html
  !!
  subroutine use_workspace_run(work_init, work_run, init_sum, run_sum, errmsg, errflg)
    real(kind=kind_phys), intent(in)  :: work_init(:)
    real(kind=kind_phys), intent(in)  :: work_run(:,:)
    real(kind=kind_phys), intent(out) :: init_sum
    real(kind=kind_phys), intent(out) :: run_sum
    character(len=*),     intent(out) :: errmsg
    integer,              intent(out) :: errflg

    errmsg = ''
    errflg = 0
    init_sum = sum(work_init)
    run_sum = sum(work_run)
  end subroutine use_workspace_run

end module use_workspace
