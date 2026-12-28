! Every check reaches the ten routines through these F77 names. Each call writes
! the bits of its outputs to fort.77. The original and the modern build share
! this file, so all three checks compare in exactly the same way.
module result_log
  use, intrinsic :: iso_fortran_env, only: int64
  implicit none
  interface note
    module procedure note_int, note_real
  end interface
contains
  subroutine tag(name)
    character(*), intent(in) :: name
    write (77, '(/a)', advance='no') name
  end subroutine
  subroutine note_int(v)
    integer, intent(in) :: v(:)
    write (77, '(*(1x,"i",i0))', advance='no') v
  end subroutine
  subroutine note_real(v)
    double precision, intent(in) :: v(:)
    integer :: n
    do n = 1, size(v)
      write (77, '(1x,"r",z16.16)', advance='no') transfer(v(n), 0_int64)
    end do
  end subroutine
end module

subroutine dxset(irad, nradpl, dzero, nbits, ierror)
  use result_log
  implicit none
  integer :: irad, nradpl, nbits, ierror
  double precision :: dzero
  integer :: nbitsf, l, l2, kmax, nlg102, mlg102, lg102(21)
  double precision :: radix, radixl, rad2l, dlg10r
  common /dxblk1/ nbitsf
  common /dxblk2/ radix, radixl, rad2l, dlg10r, l, l2, kmax
  common /dxblk3/ nlg102, mlg102, lg102
  call impl_dxset(irad, nradpl, dzero, nbits, ierror)
  call tag('dxset')
  call note([ierror, nbitsf, l, l2, kmax, nlg102, mlg102])
  call note(lg102(1:max(0, min(21, nlg102 + 1))))
  call note([radix, radixl, rad2l, dlg10r])
end subroutine

subroutine dxadd(x, ix, y, iy, z, iz, ierror)
  use result_log
  implicit none
  double precision :: x, y, z
  integer :: ix, iy, iz, ierror
  call impl_dxadd(x, ix, y, iy, z, iz, ierror)
  call tag('dxadd'); call note([z]); call note([iz, ierror])
end subroutine

subroutine dxadj(x, ix, ierror)
  use result_log
  implicit none
  double precision :: x
  integer :: ix, ierror
  call impl_dxadj(x, ix, ierror)
  call tag('dxadj'); call note([x]); call note([ix, ierror])
end subroutine

subroutine dxred(x, ix, ierror)
  use result_log
  implicit none
  double precision :: x
  integer :: ix, ierror
  call impl_dxred(x, ix, ierror)
  call tag('dxred'); call note([x]); call note([ix, ierror])
end subroutine

subroutine dxc210(k, z, j, ierror)
  use result_log
  implicit none
  integer :: k, j, ierror
  double precision :: z
  call impl_dxc210(k, z, j, ierror)
  call tag('dxc210'); call note([z]); call note([j, ierror])
end subroutine

subroutine dxcon(x, ix, ierror)
  use result_log
  implicit none
  double precision :: x
  integer :: ix, ierror
  call impl_dxcon(x, ix, ierror)
  call tag('dxcon'); call note([x]); call note([ix, ierror])
end subroutine

subroutine dbspvn(t, jhigh, k, index, x, ileft, vnikx, work, iwork)
  use result_log
  implicit none
  double precision :: t(*), x, vnikx(*), work(*)
  integer :: jhigh, k, index, ileft, iwork, before
  logical :: valid
  valid = k >= 1 .and. jhigh >= 1 .and. jhigh <= k .and. index >= 1 .and. index <= 2
  if (valid) valid = x >= t(ileft) .and. x <= t(ileft + 1)
  before = iwork
  call impl_dbspvn(t, jhigh, k, index, x, ileft, vnikx, work, iwork)
  call tag('dbspvn')
  if (.not. valid) then
    ! IWORK may be an unset variable of the caller; only a change to it counts
    call note([iwork - before])
  else
    call note([iwork])
    if (iwork >= 1 .and. iwork <= k) call note(vnikx(1:iwork))
  end if
end subroutine

subroutine dintrv(xt, lxt, x, ilo, ileft, mflag)
  use result_log
  implicit none
  double precision :: xt(*), x
  integer :: lxt, ilo, ileft, mflag
  call impl_dintrv(xt, lxt, x, ilo, ileft, mflag)
  call tag('dintrv'); call note([ilo, ileft, mflag])
end subroutine

double precision function dgamln(z, ierr)
  use result_log
  implicit none
  double precision :: z, impl_dgamln
  integer :: ierr
  dgamln = impl_dgamln(z, ierr)
  call tag('dgamln'); call note([dgamln]); call note([ierr])
end function

integer function j4save(iwhich, ivalue, iset)
  use result_log
  implicit none
  integer :: iwhich, ivalue, impl_j4save
  logical :: iset
  j4save = impl_j4save(iwhich, ivalue, iset)
  call tag('j4save'); call note([j4save])
end function
