program test_init_dim_allocate

  use, intrinsic :: iso_fortran_env, only: output_unit, error_unit

  use ccpp_kinds, only: kind_phys

  use data, only: init_sum, run_sum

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
  integer :: step
  ! nw = 4, nlev = 3: init_sum = 10, run_sum = 6*10 = 60.
  real(kind=kind_phys), parameter :: expected_init = 10.0_kind_phys
  real(kind=kind_phys), parameter :: expected_run  = 60.0_kind_phys
  real(kind=kind_phys), parameter :: tol = 1.0e-6_kind_phys

  call ccpp_register(suite_name=trim(ccpp_suite), errmsg=errmsg, errflg=errflg)
  call check_err('ccpp_register', errflg, errmsg)

  ! init_fields must not allocate the lazy arrays.
  call ccpp_init(suite_name=trim(ccpp_suite), errmsg=errmsg, errflg=errflg)
  call check_err('ccpp_init', errflg, errmsg)

  ! Sets nw, then allocates and fills work_init.
  call ccpp_physics_init(lb=1, ub=1, nthreads=1, nphys_threads=1, thread_num=1, &
      suite_name=trim(ccpp_suite), group_name='all', errmsg=errmsg, errflg=errflg)
  call check_err('ccpp_physics_init', errflg, errmsg)

  ! Two steps: a re-allocation would lose work_init (filled only at init).
  do step = 1, 2
    init_sum = -1.0_kind_phys
    run_sum  = -1.0_kind_phys

    call ccpp_physics_timestep_init(lb=1, ub=1, nthreads=1, nphys_threads=1, thread_num=1, &
        suite_name=trim(ccpp_suite), group_name='all', errmsg=errmsg, errflg=errflg)
    call check_err('ccpp_physics_timestep_init', errflg, errmsg)

    call ccpp_physics_run(lb=1, ub=1, nthreads=1, nphys_threads=1, thread_num=1, &
        suite_name=trim(ccpp_suite), group_name='all', errmsg=errmsg, errflg=errflg)
    call check_err('ccpp_physics_run', errflg, errmsg)

    if (abs(init_sum - expected_init) > tol .or. abs(run_sum - expected_run) > tol) then
      write(error_unit, '(a,i0,4(a,f0.6))') 'Error in step ', step, &
          ': init_sum=', init_sum, ' expected ', expected_init, &
          ', run_sum=', run_sum, ' expected ', expected_run
      stop 1
    end if
    write(output_unit, '(a,i0,2(a,f0.6))') 'PASS: step ', step, &
        ': init_sum=', init_sum, ', run_sum=', run_sum

    call ccpp_physics_timestep_final(lb=1, ub=1, nthreads=1, nphys_threads=1, thread_num=1, &
        suite_name=trim(ccpp_suite), group_name='all', errmsg=errmsg, errflg=errflg)
    call check_err('ccpp_physics_timestep_final', errflg, errmsg)
  end do

  call ccpp_physics_final(lb=1, ub=1, nthreads=1, nphys_threads=1, thread_num=1, &
      suite_name=trim(ccpp_suite), group_name='all', errmsg=errmsg, errflg=errflg)
  call check_err('ccpp_physics_final', errflg, errmsg)

  ! final_fields frees the lazy arrays.
  call ccpp_final(suite_name=trim(ccpp_suite), errmsg=errmsg, errflg=errflg)
  call check_err('ccpp_final', errflg, errmsg)

  write(output_unit, '(a)') 'PASS: init_dim_allocate test completed'

contains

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
