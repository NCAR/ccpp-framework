! Init-time dimension derived from the registered constituents, sizing a
! lazily allocated suite workspace that also has a constituent-count axis.
!
! init:           nadv = (advected constituents) + instance, so the size
!                 differs per instance and from the constituent count.
! run:            ws(nadv, ncon) = column/level sums of each constituent.
! timestep_final: re-checks ws from suite storage against the constituents.

module const_workspace

  use ccpp_kinds, only: kind_phys
  use ccpp_constituent_prop_mod, only: ccpp_constituent_prop_ptr_t

  implicit none
  private

  public :: const_workspace_init
  public :: const_workspace_run
  public :: const_workspace_timestep_final

contains

  !> \section arg_table_const_workspace_init  Argument Table
  !! \htmlinclude arg_table_const_workspace_init.html
  !!
  subroutine const_workspace_init(instance, ncon, props, nadv, errcode, errmsg)
    integer, intent(in) :: instance
    integer, intent(in) :: ncon
    type(ccpp_constituent_prop_ptr_t), intent(in) :: props(:)
    integer, intent(out) :: nadv
    integer, intent(out) :: errcode
    character(len=512), intent(out) :: errmsg

    integer :: m
    logical :: advected

    errcode = 0
    errmsg = ''
    nadv = instance
    do m = 1, ncon
      call props(m)%is_advected(advected, errcode, errmsg)
      if (errcode /= 0) return
      if (advected) nadv = nadv + 1
    end do
  end subroutine const_workspace_init

  !> \section arg_table_const_workspace_run  Argument Table
  !! \htmlinclude arg_table_const_workspace_run.html
  !!
  subroutine const_workspace_run(instance, ncon, nadv, const, ws, errcode, errmsg)
    integer, intent(in) :: instance
    integer, intent(in) :: ncon
    integer, intent(in) :: nadv
    real(kind=kind_phys), intent(in) :: const(:, :, :)
    real(kind=kind_phys), intent(out) :: ws(:, :)
    integer, intent(out) :: errcode
    character(len=512), intent(out) :: errmsg

    integer :: j, m

    call check_shape('const_workspace_run', instance, ncon, nadv, ws, errcode, errmsg)
    if (errcode /= 0) return
    do m = 1, ncon
      do j = 1, nadv
        ws(j, m) = real(j, kind_phys) * sum(const(:, :, m))
      end do
    end do
  end subroutine const_workspace_run

  !> \section arg_table_const_workspace_timestep_final  Argument Table
  !! \htmlinclude arg_table_const_workspace_timestep_final.html
  !!
  subroutine const_workspace_timestep_final(instance, ncon, nadv, const, ws, errcode, errmsg)
    integer, intent(in) :: instance
    integer, intent(in) :: ncon
    integer, intent(in) :: nadv
    real(kind=kind_phys), intent(in) :: const(:, :, :)
    real(kind=kind_phys), intent(in) :: ws(:, :)
    integer, intent(out) :: errcode
    character(len=512), intent(out) :: errmsg

    integer :: j, m
    real(kind=kind_phys) :: expected

    call check_shape('const_workspace_timestep_final', instance, ncon, nadv, ws, &
        errcode, errmsg)
    if (errcode /= 0) return
    do m = 1, ncon
      do j = 1, nadv
        expected = real(j, kind_phys) * sum(const(:, :, m))
        if (abs(ws(j, m) - expected) > 1.0e-10_kind_phys * max(1.0_kind_phys, abs(expected))) then
          write(errmsg, '(a,3(i0,a),2(es12.4,a))') 'const_workspace_timestep_final: instance ', &
              instance, ': ws(', j, ',', m, ') = ', ws(j, m), ', expected ', expected, ''
          errcode = 1
          return
        end if
      end do
    end do
  end subroutine const_workspace_timestep_final

  subroutine check_shape(caller, instance, ncon, nadv, ws, errcode, errmsg)
    character(len=*), intent(in) :: caller
    integer, intent(in) :: instance, ncon, nadv
    real(kind=kind_phys), intent(in) :: ws(:, :)
    integer, intent(out) :: errcode
    character(len=512), intent(out) :: errmsg

    errcode = 0
    errmsg = ''
    ! Both qv and cloud liquid are advected: nadv = 2 + instance.
    if (nadv /= 2 + instance .or. size(ws, 1) /= nadv .or. size(ws, 2) /= ncon) then
      write(errmsg, '(a,5(a,i0))') caller, ': instance ', instance, ': nadv = ', nadv, &
          ', shape(ws) = ', size(ws, 1), ' x ', size(ws, 2), ', ncon = ', ncon
      errcode = 1
    end if
  end subroutine check_shape

end module const_workspace
