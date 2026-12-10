!>\file use_workspace.F90
!! Second-group consumer of both lazy arrays.  Its init also fills
!! consumer_field, which producer_group sizes and allocates.

module use_workspace

  use ccpp_kinds, only: kind_phys

  implicit none

  private
  public :: use_workspace_init, use_workspace_run

contains

  !! \section arg_table_use_workspace_init Argument Table
  !! \htmlinclude use_workspace_init.html
  !!
  subroutine use_workspace_init(consumer_field, errmsg, errflg)
    real(kind=kind_phys), intent(out) :: consumer_field(:)
    character(len=*),     intent(out) :: errmsg
    integer,              intent(out) :: errflg

    integer :: i

    errmsg = ''
    errflg = 0
    do i = 1, size(consumer_field)
      consumer_field(i) = real(100 + i, kind_phys)
    end do
  end subroutine use_workspace_init

  !! \section arg_table_use_workspace_run Argument Table
  !! \htmlinclude use_workspace_run.html
  !!
  subroutine use_workspace_run(work_init, work_run, consumer_field, init_sum, run_sum, &
      consumer_sum, errmsg, errflg)
    real(kind=kind_phys), intent(in)  :: work_init(:)
    real(kind=kind_phys), intent(in)  :: work_run(:,:)
    real(kind=kind_phys), intent(in)  :: consumer_field(:)
    real(kind=kind_phys), intent(out) :: init_sum
    real(kind=kind_phys), intent(out) :: run_sum
    real(kind=kind_phys), intent(out) :: consumer_sum
    character(len=*),     intent(out) :: errmsg
    integer,              intent(out) :: errflg

    errmsg = ''
    errflg = 0
    init_sum = sum(work_init)
    run_sum = sum(work_run)
    consumer_sum = sum(consumer_field)
  end subroutine use_workspace_run

end module use_workspace
