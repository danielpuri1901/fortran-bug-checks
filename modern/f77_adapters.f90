! Test glue, not under test: exposes the module procedures to F77 callers.
! COMMON is written only here, because other SLATEC routines still read it.
subroutine impl_dxset(irad, nradpl, dzero, nbits, ierror)
  use extended_range
  implicit none
  integer :: irad, nradpl, nbits, ierror
  double precision :: dzero
  integer :: c_nbitsf, c_l, c_l2, c_kmax, c_nlg102, c_mlg102, c_lg102(21)
  double precision :: c_radix, c_radixl, c_rad2l, c_dlg10r
  common /dxblk1/ c_nbitsf
  common /dxblk2/ c_radix, c_radixl, c_rad2l, c_dlg10r, c_l, c_l2, c_kmax
  common /dxblk3/ c_nlg102, c_mlg102, c_lg102
  call dxset(irad, nradpl, dzero, nbits, ierror)
  c_nbitsf = nbitsf
  c_radix = radix; c_radixl = radixl; c_rad2l = rad2l; c_dlg10r = dlg10r
  c_l = l; c_l2 = l2; c_kmax = kmax
  c_nlg102 = nlg102; c_mlg102 = mlg102; c_lg102 = lg102
end subroutine

subroutine impl_dxadd(x, ix, y, iy, z, iz, ierror)
  use extended_range, only: dxadd
  implicit none
  double precision :: x, y, z
  integer :: ix, iy, iz, ierror
  call dxadd(x, ix, y, iy, z, iz, ierror)
end subroutine

subroutine impl_dxadj(x, ix, ierror)
  use extended_range, only: dxadj
  implicit none
  double precision :: x
  integer :: ix, ierror
  call dxadj(x, ix, ierror)
end subroutine

subroutine impl_dxred(x, ix, ierror)
  use extended_range, only: dxred
  implicit none
  double precision :: x
  integer :: ix, ierror
  call dxred(x, ix, ierror)
end subroutine

subroutine impl_dxc210(k, z, j, ierror)
  use extended_range, only: dxc210
  implicit none
  integer :: k, j, ierror
  double precision :: z
  call dxc210(k, z, j, ierror)
end subroutine

subroutine impl_dxcon(x, ix, ierror)
  use extended_range, only: dxcon
  implicit none
  double precision :: x
  integer :: ix, ierror
  call dxcon(x, ix, ierror)
end subroutine

subroutine impl_dbspvn(t, jhigh, k, index, x, ileft, vnikx, work, iwork)
  use bsplines, only: dbspvn
  implicit none
  double precision :: t(*), x, vnikx(*), work(*)
  integer :: jhigh, k, index, ileft, iwork
  call dbspvn(t, jhigh, k, index, x, ileft, vnikx, work, iwork)
end subroutine

subroutine impl_dintrv(xt, lxt, x, ilo, ileft, mflag)
  use bsplines, only: dintrv
  implicit none
  double precision :: xt(*), x
  integer :: lxt, ilo, ileft, mflag
  call dintrv(xt, lxt, x, ilo, ileft, mflag)
end subroutine

double precision function impl_dgamln(z, ierr)
  use log_gamma_function, only: dgamln
  implicit none
  double precision :: z
  integer :: ierr
  impl_dgamln = dgamln(z, ierr)
end function

integer function impl_j4save(iwhich, ivalue, iset)
  use error_state, only: j4save
  implicit none
  integer :: iwhich, ivalue
  logical :: iset
  impl_j4save = j4save(iwhich, ivalue, iset)
end function
