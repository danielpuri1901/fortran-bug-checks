! Machine constants. SLATEC ships these three functions with every value
! commented out, so each user must supply them. These are ours (IEEE 754).
integer function i1mach(i)
  implicit none
  integer, intent(in) :: i
  integer, parameter :: v(16) = [5, 6, 6, 6, 32, 4, 2, 31, huge(0), &
                                 2, 24, -125, 128, 53, -1021, 1024]
  i1mach = v(i)
end function

double precision function d1mach(i)
  implicit none
  integer, intent(in) :: i
  select case (i)
  case (1); d1mach = tiny(1d0)
  case (2); d1mach = huge(1d0)
  case (3); d1mach = epsilon(1d0)/2
  case (4); d1mach = epsilon(1d0)
  case default; d1mach = log10(2d0)
  end select
end function

real function r1mach(i)
  implicit none
  integer, intent(in) :: i
  select case (i)
  case (1); r1mach = tiny(1.0)
  case (2); r1mach = huge(1.0)
  case (3); r1mach = epsilon(1.0)/2
  case (4); r1mach = epsilon(1.0)
  case default; r1mach = log10(2.0)
  end select
end function
