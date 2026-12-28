! Modernized SLATEC J4SAVE: the saved state of the XERROR package.
module error_state
  implicit none

contains

  integer function j4save(iwhich, ivalue, iset)
    integer, intent(in) :: iwhich, ivalue
    logical, intent(in) :: iset
    integer, save :: iparam(9) = [0, 2, 0, 10, 1, 0, 0, 0, 0]

    j4save = iparam(iwhich)
    if (iset) iparam(iwhich) = ivalue
  end function

end module
