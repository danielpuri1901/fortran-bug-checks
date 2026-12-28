! Check 1, the baseline. Independent calls with inputs drawn from the documented
! argument ranges. One process is one block of 100 calls per routine; the runner
! starts 100 blocks, so each routine gets 10,000 calls. The seed is the block number.
program random_check
  implicit none
  integer, parameter :: calls = 100
  integer :: nbitsf, l, l2, kmax, nlg102, mlg102, lg102(21)
  double precision :: radix, radixl, rad2l, dlg10r
  common /dxblk1/ nbitsf
  common /dxblk2/ radix, radixl, rad2l, dlg10r, l, l2, kmax
  common /dxblk3/ nlg102, mlg102, lg102
  integer :: block_number, n, seed_size, i, ierr
  integer, allocatable :: seed(:)
  character(16) :: arg

  call get_command_argument(1, arg)
  read (arg, *) block_number
  call random_seed(size=seed_size)
  allocate (seed(seed_size))
  seed = [(20261228 + 7919*block_number + 104729*n, n=1, seed_size)]
  call random_seed(put=seed)
  call xsetf(0)

  call random_setup(ierr)
  if (ierr /= 0) call dxset(0, 0, 0d0, 0, ierr)
  do i = 1, calls
    call random_setup(ierr)
    call one_add
    call one_adj_red_con
    call one_c210
    call one_spline
    call one_interval
    call one_gamma
  end do
  do i = 1, calls
    call one_saved
  end do

contains

  integer function pick(lo, hi)
    integer, intent(in) :: lo, hi
    double precision :: u
    call random_number(u)
    pick = lo + min(hi - lo, int(u*(dble(hi) - lo + 1)))
  end function

  double precision function uniform(lo, hi)
    double precision, intent(in) :: lo, hi
    call random_number(uniform)
    uniform = lo + uniform*(hi - lo)
  end function

  ! a signed integer whose magnitude is log-uniform in 0..top
  integer function signed_index(top)
    integer, intent(in) :: top
    signed_index = min(top, int(exp(uniform(0d0, log(top + 1d0)))) - 1)
    if (pick(0, 1) == 1) signed_index = -signed_index
  end function

  ! a signed double with binary exponent uniform in -e..e
  double precision function principal(e)
    integer, intent(in) :: e
    principal = uniform(1d0, 2d0)*2d0**pick(-e, e - 1)
    if (pick(0, 1) == 1) principal = -principal
  end function

  subroutine random_setup(ierr)
    integer, intent(out) :: ierr
    integer :: irad, nradpl, nbits
    double precision :: dzero
    irad = 0; nradpl = 0; nbits = 0; dzero = 0
    if (pick(0, 1) == 1) then
      irad = 2**pick(1, 4)
      if (pick(0, 1) == 1) nradpl = pick(1, 120/nint(log(dble(irad))/log(2d0)))
      ! With DZERO = 0, DXSET takes the exponent range from I1MACH, which counts
      ! in base 2. Any other IRAD then breaks the documented rule that the four
      ! constants describe one computer, and RAD2L overflows.
      if (pick(0, 1) == 1 .or. irad /= 2) dzero = 10d0**uniform(20d0, 307d0)
      if (pick(0, 1) == 1) nbits = pick(15, 31)
    end if
    call dxset(irad, nradpl, dzero, nbits, ierr)
  end subroutine

  ! binary exponent of radix**(2l), the documented bound of a principal part
  integer function bound()
    bound = min(1022, int(l2*log(radix)/log(2d0)))
  end function

  subroutine one_add
    double precision :: x, y, z
    integer :: ix, iy, iz, ierr
    x = principal(bound()); y = principal(bound())
    ix = signed_index(kmax); iy = signed_index(kmax)
    z = 0; iz = 0
    call dxadd(x, ix, y, iy, z, iz, ierr)
  end subroutine

  subroutine one_adj_red_con
    double precision :: x, x0
    integer :: ix, ix0, ierr
    x0 = principal(1022); ix0 = signed_index(kmax)
    x = x0; ix = ix0
    call dxadj(x, ix, ierr)
    x0 = principal(bound()); ix0 = signed_index(kmax)
    x = x0; ix = ix0
    call dxred(x, ix, ierr)
    x = x0; ix = ix0
    call dxcon(x, ix, ierr)
  end subroutine

  subroutine one_c210
    double precision :: z
    integer :: k, j, ierr
    k = signed_index(int(min(dble(mlg102)**2 - 1, 2d9)))
    z = 0; j = 0
    call dxc210(k, z, j, ierr)
  end subroutine

  subroutine sorted_knots(t, n)
    integer, intent(in) :: n
    double precision, intent(out) :: t(n)
    integer :: m
    t(1) = uniform(-10d0, 10d0)
    do m = 2, n
      t(m) = t(m - 1)
      if (pick(0, 4) > 0) t(m) = t(m) + uniform(0d0, 1d0)
    end do
  end subroutine

  subroutine one_spline
    double precision :: t(64), vnikx(24), work(48), x
    integer :: k, nb, jhigh, ileft, iwork, m
    k = pick(1, 20)
    nb = pick(k, 40)
    do
      call sorted_knots(t(1:nb + k), nb + k)
      if (t(nb + 1) > t(k)) exit
    end do
    x = uniform(t(k), t(nb + 1))
    ileft = k
    do m = k, nb
      if (t(m) <= x .and. t(m) < t(m + 1)) ileft = m
    end do
    jhigh = pick(1, k)
    vnikx = 0; work = 0; iwork = 0
    call dbspvn(t, jhigh, k, 1, x, ileft, vnikx, work, iwork)
  end subroutine

  subroutine one_interval
    double precision :: xt(200), x
    integer :: lxt, ilo, ileft, mflag
    lxt = pick(1, 200)
    call sorted_knots(xt(1:lxt), lxt)
    x = uniform(xt(1) - 1d0, xt(lxt) + 1d0)
    ilo = 1
    call dintrv(xt, lxt, x, ilo, ileft, mflag)
  end subroutine

  subroutine one_gamma
    double precision :: z, r, dgamln
    integer :: ierr
    z = 10d0**uniform(-10d0, 10d0)
    r = dgamln(z, ierr)
  end subroutine

  ! last, because it changes the state of the error handler
  subroutine one_saved
    integer :: which, value, old, j4save
    which = pick(1, 9)
    value = pick(0, 99)
    if (which == 2) value = pick(-2, 2)
    old = j4save(which, value, pick(0, 1) == 1)
  end subroutine

end program
