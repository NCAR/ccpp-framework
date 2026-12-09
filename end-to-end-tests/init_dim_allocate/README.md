# init_dim_allocate test

Covers lazy allocation of suite-owned, **non-allocatable** variables whose
dimension a scheme sets in the `init` phase.

`suite_data_init_fields` runs at the start of `<suite>_init`, before any
`init` scheme, so it cannot size these arrays.  Instead
`validate_init_dimensions` marks them `lazy_alloc` and the group caps emit

    if (.not. allocated(ccpp_suite_data(...)%x)) then
      allocate(ccpp_suite_data(...)%x(...))
    end if

in the `init` phase only: before the first `init` scheme call that
references each one, and at the end of the `init` of the group that last
writes its dimension.  Later phases (including a possibly threaded `run`)
never allocate; they only check `allocated(...)` and return an error if
the sizing group's `init` has not run.

- `size_workspace` (producer_group, init) sets `init_workspace_dimension`.
- `fill_workspace` (producer_group) produces
  - `init_sized_field` in **init**, after the dimension is set in the same
    phase (allocated inside `producer_group_init`);
  - `init_sized_run_field` in **run**, sized by the init-set dimension AND
    the host-module `vertical_layer_dimension` (so the group cap must USE
    the host symbol for the allocation bound).  It is allocated at the end
    of `producer_group_init`, not in `producer_group_run`.
- `use_workspace` (consumer_group, run) reads both: its check must find
  them already allocated.

The driver runs two timesteps and checks both checksums each time; since
`init_sized_field` is filled only at init, a re-allocation on the second
step would lose its contents.  Each producer also checks the shape it
receives.  `suite_data_final_fields` frees both arrays.

Compare `suite_allocate`, where the dimension is set in `timestep_init`:
the size can change after allocation, so there the variable must be
`allocatable` and the producing scheme allocates it.
