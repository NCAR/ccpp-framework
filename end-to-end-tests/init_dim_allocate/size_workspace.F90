!>\file size_workspace.F90
!! Sets the workspace dimension in INIT, after suite_data_init_fields, so
!! arrays sized by it are allocated lazily by the group caps.  Each physics
!! re-init sets a size (4, 5, 3, then 3 again) to test reallocation.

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

    integer, parameter :: sizes(4) = [4, 5, 3, 3]
    integer, save :: ncalls = 0

    errmsg = ''
    errflg = 0
    ncalls = ncalls + 1
    if (ncalls > size(sizes)) then
      errmsg = 'size_workspace_init: called more often than expected'
      errflg = 1
      return
    end if
    nw = sizes(ncalls)
  end subroutine size_workspace_init

end module size_workspace
