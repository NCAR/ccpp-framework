# init_dim_allocate test

Covers suite-owned, **non-allocatable** variables whose dimension a scheme
sets in the `init` phase.

`suite_data_init_fields` runs at the start of `<suite>_init`, before any
`init` scheme, so it cannot size these arrays.  Instead
`plan_lazy_allocations` marks them `lazy_alloc`, and the suite cap's
`suite_physics_timestep_init` and `suite_physics_final` emit, before
calling any group:

    if (allocated(ccpp_suite_data(...)%x)) then
      if (ubound(ccpp_suite_data(...)%x, 1) /= n ...) deallocate(ccpp_suite_data(...)%x)
    end if
    if (.not. allocated(ccpp_suite_data(...)%x)) allocate(ccpp_suite_data(...)%x(...))

A group reaches `run` and `timestep_final` only through its
`timestep_init`, so every use is covered.  The arrays may not be used in
`register` or `init` (capgen rejects that).

- `size_workspace` (producer_group, init) sets `init_workspace_dimension`.
- `fill_workspace` (producer_group) fills
  - `init_sized_field` in **timestep_init**;
  - `init_sized_run_field` in **run**, also sized by the host-module
    `vertical_layer_dimension` (so the suite cap must USE it).
- `use_workspace` (consumer_group) checksums both in **run** and checks
  the shape of `init_sized_run_field` in **final**.

The driver:

1. Runs three physics init/final cycles (`ccpp_physics_final` does not
   free the arrays; only `ccpp_final` does).  `size_workspace` sets a new
   size each time (4, 5, 3), so `timestep_init` must reallocate.  Each
   cycle runs two timesteps and checks both checksums.
2. Runs physics init then final with no timestep (size 6), so
   `ccpp_physics_final` itself must reallocate.

`suite_data_final_fields` frees both arrays.

Compare `suite_allocate`, where the dimension is set in `timestep_init`:
the size can change after allocation, so there the variable must be
`allocatable` and the producing scheme allocates it.
