# init_dim_allocate test

Covers lazy allocation of suite-owned, **non-allocatable** variables whose
dimension a scheme sets in the `init` phase.

`suite_data_init_fields` runs at the start of `<suite>_init`, before any
`init` scheme, so it cannot size these arrays.  Instead
`validate_init_dimensions` marks them `lazy_alloc` and the group caps emit

    if (allocated(ccpp_suite_data(...)%x)) then
      if (ubound(ccpp_suite_data(...)%x, 1) /= n ...) then
        deallocate(ccpp_suite_data(...)%x)
      end if
    end if
    if (.not. allocated(ccpp_suite_data(...)%x)) then
      allocate(ccpp_suite_data(...)%x(...))
    end if

in one place only: the `init` of the group that last writes the
dimension, right after that write.  The array is reallocated only if its
bounds changed, so a same-size re-init keeps its contents.  Every other
use, in any phase or group (including other groups' `init`), only checks
`allocated(...)` and returns an error naming the sizing group if its
`init` has not run.  No phase after `init` ever allocates.

- `size_workspace` (producer_group, init) sets `init_workspace_dimension`;
  `producer_group_init` (re)allocates all three arrays right after it.
- `fill_workspace` (producer_group) produces
  - `init_sized_field` in **init**, later in the same phase;
  - `init_sized_run_field` in **run**, also sized by the host-module
    `vertical_layer_dimension` (so the group cap must USE it).
- `use_workspace` (consumer_group) fills `consumer_filled_field` in its
  **init** (sized and allocated by producer_group) and reads all three in
  **run**.

The driver:

1. Calls `consumer_group`'s init alone, before `producer_group`'s, and
   expects the "not allocated" error.
2. Runs three physics init/final cycles (`ccpp_physics_final` does not
   free the arrays; only `ccpp_final` does).  `size_workspace` sets a new
   size each time (4, 5, 3), so the arrays must be reallocated.  Each
   cycle runs two timesteps and checks all three checksums.
3. Finalises and re-initialises `producer_group` only, with the same size.
   `consumer_group` is not re-initialised, so `consumer_filled_field` must
   keep its contents.

`suite_data_final_fields` frees all three arrays.

Compare `suite_allocate`, where the dimension is set in `timestep_init`:
the size can change after allocation, so there the variable must be
`allocatable` and the producing scheme allocates it.
