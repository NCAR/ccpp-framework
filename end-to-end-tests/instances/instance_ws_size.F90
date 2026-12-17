!>\file instance_ws_size.F90
!! Sets a per-instance workspace size in init (nw = 2 + instance).

module instance_ws_size

  implicit none

  private
  public :: instance_ws_size_init

contains

  !! \section arg_table_instance_ws_size_init Argument Table
  !! \htmlinclude instance_ws_size_init.html
  !!
  subroutine instance_ws_size_init(instance, nw, errmsg, errflg)
    integer,          intent(in)  :: instance
    integer,          intent(out) :: nw
    character(len=*), intent(out) :: errmsg
    integer,          intent(out) :: errflg

    errmsg = ''
    errflg = 0
    nw = 2 + instance
  end subroutine instance_ws_size_init

end module instance_ws_size
