! Witness search, not one of the three checks. It asks: is there any legal call,
! or sequence of calls, where a planted bug changes an output bit? It has its own
! seeds, favours edge values, and carries state from call to call. It logs
! through checks/shim.f90, so the runner compares it like a check.
program witness_search
  implicit none
  integer :: nbitsf, l, l2, kmax, nlg102, mlg102, lg102(21)
  double precision :: radix, radixl, rad2l, dlg10r
  common /dxblk1/ nbitsf
  common /dxblk2/ radix, radixl, rad2l, dlg10r, l, l2, kmax
  common /dxblk3/ nlg102, mlg102, lg102
  integer :: process, n, seed_size, i, ierr
  integer, allocatable :: seed(:)
  character(16) :: arg

  call get_command_argument(1, arg)
  read (arg, *) process
  call random_seed(size=seed_size)
  allocate (seed(seed_size))
  seed = [(975318642 - 15485863*process + 32452843*n, n=1, seed_size)]
  call random_seed(put=seed)
  call xsetf(0)

  call setup(ierr)
  if (ierr /= 0) call dxset(0, 0, 0d0, 0, ierr)
  if (ierr /= 0) stop
  do i = 1, 150
    if (chance(20)) call setup(ierr)
    call extended_calls
    call spline_sequence
    call interval_sequence
    call gamma_calls
  end do
  do i = 1, 100
    call saved_calls
  end do

contains

  integer function pick(lo, hi)
    integer, intent(in) :: lo, hi
    double precision :: u
    call random_number(u)
    pick = lo + min(hi - lo, int(u*(dble(hi) - lo + 1)))
  end function

  logical function chance(percent)
    integer, intent(in) :: percent
    chance = pick(1, 100) <= percent
  end function

  double precision function uniform(lo, hi)
    double precision, intent(in) :: lo, hi
    call random_number(uniform)
    uniform = lo + uniform*(hi - lo)
  end function

  ! any documented setup, sometimes one that returns a documented error flag
  subroutine setup(ierr)
    integer, intent(out) :: ierr
    integer :: irad, nradpl, nbits
    double precision :: dzero
    irad = 0; nradpl = 0; nbits = 0; dzero = 0
    if (chance(70)) then
      irad = 2**pick(1, 4)
      if (chance(70)) nradpl = pick(1, 121)
      if (chance(60) .or. irad /= 2) dzero = 10d0**uniform(2d0, 307.9d0)
      if (chance(60)) nbits = pick(14, 31)
      if (chance(5)) irad = pick(1, 20)
      if (irad /= 2 .and. dzero == 0) dzero = 1d300
    end if
    call dxset(irad, nradpl, dzero, nbits, ierr)
  end subroutine

  ! a principal part inside radix**(-2l) .. radix**(2l), or zero
  double precision function principal()
    double precision :: edges(8)
    integer :: e
    e = min(1022, int(l2*log(radix)/log(2d0)))
    edges = [1d0, radixl, 1/radixl, rad2l, 1/rad2l, 0d0, 2d0, 0.5d0]
    select case (pick(1, 4))
    case (1)
      principal = edges(pick(1, 8))
    case (2)
      principal = edges(pick(1, 5))
      principal = nearest(principal, dble(2*pick(0, 1) - 1))
    case default
      principal = uniform(1d0, 2d0)*2d0**pick(-e, e - 1)
    end select
    principal = max(-rad2l, min(rad2l, principal))
    if (principal /= 0 .and. abs(principal) < 1/rad2l) principal = 1/rad2l
    if (chance(50)) principal = -principal
  end function

  ! an auxiliary index with |ix| <= kmax
  integer function aux()
    integer :: edges(6)
    edges = [0, l, l2, 3*l, 6*l, kmax]
    select case (pick(1, 5))
    case (1); aux = edges(pick(1, 6)) + pick(-2, 2)
    case (2); aux = pick(-8, 8)*l + pick(-2, 2)
    case (3); aux = pick(0, kmax)
    case (4); aux = kmax - pick(0, 3*l)
    case default; aux = int(exp(uniform(0d0, log(kmax + 1d0)))) - 1
    end select
    aux = max(-kmax, min(kmax, aux))
    if (chance(50)) aux = -aux
  end function

  subroutine extended_calls
    double precision :: x, y, z, v
    integer :: ix, iy, iz, j, k, m, ierr
    do m = 1, 8
      x = principal(); ix = aux(); y = principal(); iy = aux()
      if (chance(30)) iy = max(-kmax, min(kmax, ix + pick(-4, 4)*l + pick(-1, 1)))
      if (chance(10)) y = -x
      if (chance(10)) y = x
      z = 0; iz = 0
      call dxadd(x, ix, y, iy, z, iz, ierr)
      v = x; j = ix
      call dxadj(v, j, ierr)
      v = x; j = ix
      call dxred(v, j, ierr)
      v = y; j = iy
      if (chance(50)) j = pick(-3*l2, 3*l2)
      call dxcon(v, j, ierr)
      k = 0
      select case (pick(1, 3))
      case (1); k = pick(0, 4)*mlg102 + pick(-1, 1)
      case (2); k = int(uniform(0d0, min(dble(mlg102)**2, 2d9)))
      case (3); if (mlg102 <= 32768) k = mlg102*(mlg102 - 1) + pick(-2, mlg102)
      end select
      if (chance(50)) k = -k
      z = 0; j = 0
      call dxc210(k, z, j, ierr)
    end do
  end subroutine

  subroutine knots(t, n)
    integer, intent(in) :: n
    double precision, intent(out) :: t(n)
    integer :: m
    logical :: whole
    whole = chance(30)
    t(1) = pick(-10, 10)
    do m = 2, n
      t(m) = t(m - 1)
      if (chance(75)) then
        if (whole) then
          t(m) = t(m) + 1
        else
          t(m) = t(m) + uniform(0d0, 2d0)
        end if
      end if
    end do
  end subroutine

  ! T(K) <= X <= T(N+1); later calls with INDEX = 2 raise the order
  subroutine spline_sequence
    double precision :: t(64), vnikx(24), work(48), x
    integer :: k, nb, jhigh, ileft, iwork, m, point
    k = pick(1, 20)
    nb = pick(k, 40)
    do
      call knots(t(1:nb + k), nb + k)
      if (t(nb + 1) > t(k)) exit
    end do
    do point = 1, 3
      x = uniform(t(k), t(nb + 1))
      if (chance(25)) x = t(pick(k, nb + 1))
      ileft = 0
      do m = k, nb
        if (t(m) <= x .and. t(m) < t(m + 1)) ileft = m
      end do
      vnikx = 0; work = 0; iwork = 0
      jhigh = pick(1, k)
      call dbspvn(t, jhigh, k, 1, x, ileft, vnikx, work, iwork)
      do while (jhigh < k)
        jhigh = pick(jhigh + 1, k)
        call dbspvn(t, jhigh, k, 2, x, ileft, vnikx, work, iwork)
      end do
    end do
  end subroutine

  ! ILO starts at 1 and is then carried across calls on the same knots
  subroutine interval_sequence
    double precision :: xt(200), x
    integer :: lxt, ilo, ileft, mflag, m
    lxt = pick(1, 200)
    if (chance(30)) lxt = pick(1, 4)
    call knots(xt(1:lxt), lxt)
    ilo = 1
    do m = 1, 20
      x = uniform(xt(1) - 1d0, xt(lxt) + 1d0)
      if (chance(40)) x = xt(pick(1, lxt))
      if (chance(10)) x = nearest(x, dble(2*pick(0, 1) - 1))
      call dintrv(xt, lxt, x, ilo, ileft, mflag)
    end do
  end subroutine

  subroutine gamma_calls
    double precision :: z, r, dgamln
    integer :: m, ierr
    do m = 1, 12
      select case (pick(1, 6))
      case (1); z = pick(0, 103)
      case (2); z = nearest(dble(pick(1, 102)), dble(2*pick(0, 1) - 1))
      case (3); z = uniform(0d0, 130d0)
      case (4); z = 10d0**uniform(-300d0, 300d0)
      case (5); z = uniform(0d0, 25d0)
      case default; z = -uniform(0d0, 5d0)
      end select
      r = dgamln(z, ierr)
    end do
  end subroutine

  ! last, because it changes the state of the error handler
  subroutine saved_calls
    integer :: which, value, old, j4save
    which = pick(1, 9)
    value = pick(-5, 1000)
    if (which == 2) value = pick(-2, 2)
    old = j4save(which, value, chance(50))
  end subroutine

end program
