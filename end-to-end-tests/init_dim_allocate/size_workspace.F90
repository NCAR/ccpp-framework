!>\file size_workspace.F90
!! Sets the workspace dimension in INIT, after suite_data_init_fields, so
!! arrays sized by it are allocated lazily by the group caps.

module size_workspace

  implicit none

  private
  public :: size_workspace_init

contains

  !! \section arg_table_size_workspace_init Argument Table
  !! \htmlinclude size_workspace_init.html
  !!
  subroutine size_workspace_init(nw, errmsg, errflg)
    integer,          intent(out) :: nw
    character(len=*), intent(out) :: errmsg
    integer,          intent(out) :: errflg

    errmsg = ''
    errflg = 0
    nw = 4
  end subroutine size_workspace_init

end module size_workspace
