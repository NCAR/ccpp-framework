module data

  !! \section arg_table_data Argument Table
  !! \htmlinclude data.html
  !!
  use ccpp_kinds, only: kind_phys

  implicit none

  private

  public :: nlev, init_sum, run_sum, consumer_sum

  ! Host dimension of a lazy field: the group cap must USE it.
  integer :: nlev = 3
  real(kind=kind_phys) :: init_sum
  real(kind=kind_phys) :: run_sum
  real(kind=kind_phys) :: consumer_sum

end module data
