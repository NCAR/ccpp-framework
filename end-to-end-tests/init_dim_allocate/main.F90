program test_init_dim_allocate

  use, intrinsic :: iso_fortran_env, only: output_unit, error_unit

  use ccpp_kinds, only: kind_phys

  use data, only: init_sum, run_sum, consumer_sum

  use test_host_ccpp_cap, only: ccpp_register, &
      ccpp_init, &
      ccpp_physics_init, &
      ccpp_physics_timestep_init, &
      ccpp_physics_run, &
      ccpp_physics_timestep_final, &
      ccpp_physics_final, &
      ccpp_final

  implicit none

  character(len=*), parameter :: ccpp_suite = 'init_dim_allocate_suite'
  character(len=512) :: errmsg
  integer :: errflg
  integer :: step, cycle_num
  ! nw per physics init of producer_group (size_workspace); nlev = 3.
  integer, parameter :: sizes(3) = [4, 5, 3]
  real(kind=kind_phys), parameter :: tol = 1.0e-6_kind_phys

  call ccpp_register(suite_name=trim(ccpp_suite), errmsg=errmsg, errflg=errflg)
  call check_err('ccpp_register', errflg, errmsg)

  ! init_fields must not allocate the lazy arrays.
  call ccpp_init(suite_name=trim(ccpp_suite), errmsg=errmsg, errflg=errflg)
  call check_err('ccpp_init', errflg, errmsg)

  ! 1. Per-group init out of order: consumer_group's init uses
  !    consumer_field before producer_group has sized it.  Must error.
  call physics_init('consumer_group')
  if (errflg == 0 .or. index(errmsg, "group 'producer_group'") == 0) then
    write(error_unit, '(a,i0,2a)') 'Expected an out-of-order init error, got errflg=', &
        errflg, ', errmsg=', trim(errmsg)
    stop 1
  end if
  write(output_unit, '(2a)') 'PASS: out-of-order init rejected: ', trim(errmsg)

  ! 2. Physics init/final cycles; each re-init sets a new size (grow, then
  !    shrink), so the lazy arrays must be reallocated.  Cycle 3 is left
  !    initialised for step 3.
  do cycle_num = 1, size(sizes)
    call physics_init('all')
    call check_err('ccpp_physics_init', errflg, errmsg)
    ! Two steps: a re-allocation would lose arrays filled only at init.
    do step = 1, 2
      call check_step(sizes(cycle_num))
    end do
    if (cycle_num < size(sizes)) then
      call physics_final('all')
    end if
  end do

  ! 3. Same-size re-init of producer_group only.  consumer_group is not
  !    re-initialised, so consumer_field (filled in its init) must keep
  !    its contents: no reallocation when the bounds are unchanged.
  call physics_final('producer_group')
  call physics_init('producer_group')
  call check_err('ccpp_physics_init (producer_group)', errflg, errmsg)
  call check_step(sizes(size(sizes)))
  call physics_final('all')

  ! final_fields frees the lazy arrays.
  call ccpp_final(suite_name=trim(ccpp_suite), errmsg=errmsg, errflg=errflg)
  call check_err('ccpp_final', errflg, errmsg)

  write(output_unit, '(a)') 'PASS: init_dim_allocate test completed'

contains

  subroutine physics_init(group)
    character(len=*), intent(in) :: group
    call ccpp_physics_init(lb=1, ub=1, nthreads=1, nphys_threads=1, thread_num=1, &
        suite_name=trim(ccpp_suite), group_name=group, errmsg=errmsg, errflg=errflg)
  end subroutine physics_init

  subroutine physics_final(group)
    character(len=*), intent(in) :: group
    call ccpp_physics_final(lb=1, ub=1, nthreads=1, nphys_threads=1, thread_num=1, &
        suite_name=trim(ccpp_suite), group_name=group, errmsg=errmsg, errflg=errflg)
    call check_err('ccpp_physics_final (' // group // ')', errflg, errmsg)
  end subroutine physics_final

  ! One timestep over all groups; check the sums for workspace size nw.
  subroutine check_step(nw)
    integer, intent(in) :: nw
    real(kind=kind_phys) :: expected_init, expected_run, expected_consumer

    expected_init = real(nw * (nw + 1) / 2, kind_phys)
    expected_run = 6.0_kind_phys * expected_init
    expected_consumer = real(100 * nw, kind_phys) + expected_init
    init_sum = -1.0_kind_phys
    run_sum = -1.0_kind_phys
    consumer_sum = -1.0_kind_phys

    call ccpp_physics_timestep_init(lb=1, ub=1, nthreads=1, nphys_threads=1, thread_num=1, &
        suite_name=trim(ccpp_suite), group_name='all', errmsg=errmsg, errflg=errflg)
    call check_err('ccpp_physics_timestep_init', errflg, errmsg)
    call ccpp_physics_run(lb=1, ub=1, nthreads=1, nphys_threads=1, thread_num=1, &
        suite_name=trim(ccpp_suite), group_name='all', errmsg=errmsg, errflg=errflg)
    call check_err('ccpp_physics_run', errflg, errmsg)

    if (abs(init_sum - expected_init) > tol .or. abs(run_sum - expected_run) > tol &
        .or. abs(consumer_sum - expected_consumer) > tol) then
      write(error_unit, '(a,i0,6(a,f0.3))') 'Error for nw=', nw, &
          ': init_sum=', init_sum, ' expected ', expected_init, &
          ', run_sum=', run_sum, ' expected ', expected_run, &
          ', consumer_sum=', consumer_sum, ' expected ', expected_consumer
      stop 1
    end if
    write(output_unit, '(a,i0,3(a,f0.3))') 'PASS: nw=', nw, ': init_sum=', init_sum, &
        ', run_sum=', run_sum, ', consumer_sum=', consumer_sum

    call ccpp_physics_timestep_final(lb=1, ub=1, nthreads=1, nphys_threads=1, thread_num=1, &
        suite_name=trim(ccpp_suite), group_name='all', errmsg=errmsg, errflg=errflg)
    call check_err('ccpp_physics_timestep_final', errflg, errmsg)
  end subroutine check_step

  subroutine check_err(phase, errflg, errmsg)
    character(len=*), intent(in) :: phase
    integer,          intent(in) :: errflg
    character(len=*), intent(in) :: errmsg
    if (errflg /= 0) then
      write(error_unit, '(a)') 'An error occurred in ' // trim(phase) // ':'
      write(error_unit, '(a)') trim(errmsg)
      stop 1
    end if
  end subroutine check_err

end program test_init_dim_allocate
