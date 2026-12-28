! Check 2. Written only from the prologues in original/: smallest and largest
! sizes, zero, equal values, ends of ranges, each documented error flag, first
! and second call. One process per case, because DXSET runs only once.
program boundary_check
  implicit none
  integer :: nbitsf, l, l2, kmax, nlg102, mlg102, lg102(21)
  double precision :: radix, radixl, rad2l, dlg10r
  common /dxblk1/ nbitsf
  common /dxblk2/ radix, radixl, rad2l, dlg10r, l, l2, kmax
  common /dxblk3/ nlg102, mlg102, lg102
  integer :: c, ierr
  character(16) :: arg

  call get_command_argument(1, arg)
  read (arg, *) c
  call xsetf(0)
  select case (c)
  ! DXSET error flags 201 to 205, each with a good call and a repeat after it
  case (1); call setup_error(3, 0, 0d0, 0)
  case (2); call setup_error(2, 0, 100d0, 0)
  case (3); call setup_error(2, 0, 0d0, 14)
  case (4); call setup_error(2, 0, 0d0, 64)
  case (5); call setup_error(2, 121, 0d0, 0)
  case (6); call setup_error(2, 100, 2d0**100, 0)
  ! DXSET good values: the defaults and the ends of each range
  case (7); call extended(0, 0, 0d0, 0)
  case (8); call extended(2, 1, 0d0, 15)
  ! a radix other than the machine's own needs DZERO, see random.f90
  case (9); call extended(4, 53, 1d300, 31)
  case (10); call extended(8, 40, 1d300, 0)
  case (11); call extended(16, 30, 1d300, 0)
  case (12); call extended(2, 120, 0d0, 0)
  case (13); call extended(2, 1, 4096d0, 0)
  case (14); call splines
  case (15); call intervals
  case (16); call gammas
  case (17); call saved
  end select

contains

  subroutine setup_error(irad, nradpl, dzero, nbits)
    integer, intent(in) :: irad, nradpl, nbits
    double precision, intent(in) :: dzero
    call dxset(irad, nradpl, dzero, nbits, ierr)
    call dxset(0, 0, 0d0, 0, ierr)
    call dxset(irad, nradpl, dzero, nbits, ierr)
  end subroutine

  subroutine extended(irad, nradpl, dzero, nbits)
    integer, intent(in) :: irad, nradpl, nbits
    double precision, intent(in) :: dzero
    double precision :: xs(13), x, z
    integer :: is(17), ks(9), a, b, m, n, ix, iz, j

    call dxset(irad, nradpl, dzero, nbits, ierr)
    call dxset(irad, nradpl, dzero, nbits, ierr)
    xs = [0d0, 1d0, -1d0, 0.5d0, 1.5d0, radixl, -radixl, 1/radixl, rad2l, -1/rad2l, &
          nearest(radixl, -1d0), nearest(1/radixl, -1d0), nearest(1d0, -1d0)]
    is = [0, 1, -1, l2, -l2, 6*l, -6*l, 6*l + 1, -6*l - 1, kmax, -kmax, &
          kmax - l2, -kmax + l2, kmax - l2 + 1, -kmax + l2 - 1, l, -l]
    do a = 1, size(xs)
      do m = 1, size(is)
        x = xs(a); ix = is(m)
        call dxadj(x, ix, ierr)
        x = xs(a); ix = is(m)
        call dxred(x, ix, ierr)
        x = xs(a); ix = is(m)
        call dxcon(x, ix, ierr)
        do b = 1, size(xs)
          do n = 1, size(is), 2
            z = 0; iz = 0
            call dxadd(xs(a), is(m), xs(b), is(n), z, iz, ierr)
          end do
          z = 0; iz = 0
          call dxadd(xs(a), is(m), xs(b), is(m), z, iz, ierr)
        end do
      end do
    end do
    ks = [0, 1, mlg102 - 1, mlg102, mlg102 + 1, 2*mlg102, 0, 0, 0]
    if (mlg102 <= 32768) ks(7:9) = [mlg102*(mlg102 - 1), mlg102*(mlg102 - 1) + mlg102 - 1, mlg102*mlg102]
    do m = 1, size(ks)
      do n = -1, 1, 2
        z = 0; j = 0
        call dxc210(n*ks(m), z, j, ierr)
      end do
    end do
  end subroutine

  subroutine splines
    double precision :: t(60), vnikx(24), work(48), x
    integer :: k, n, m, iwork, jhigh, ileft, point
    do k = 1, 20, 19
      do n = k, 2*k, k
        t(1:n + k) = [(dble(min(max(m - k, 0), n - k + 1)), m=1, n + k)]
        do point = 1, 3
          x = t(k); ileft = k
          if (point == 2) then
            x = (t(k) + t(k + 1))/2
          else if (point == 3) then
            x = t(n + 1); ileft = n
          end if
          vnikx = 0; work = 0; iwork = 0
          call dbspvn(t, k, k, 1, x, ileft, vnikx, work, iwork)
          call dbspvn(t, 1, k, 1, x, ileft, vnikx, work, iwork)
          do jhigh = 2, k
            call dbspvn(t, jhigh, k, 2, x, ileft, vnikx, work, iwork)
          end do
        end do
      end do
    end do
    t(1:4) = [0d0, 1d0, 2d0, 3d0]
    iwork = 0
    call dbspvn(t, 1, 0, 1, 1.5d0, 2, vnikx, work, iwork)
    call dbspvn(t, 0, 2, 1, 1.5d0, 2, vnikx, work, iwork)
    call dbspvn(t, 3, 2, 1, 1.5d0, 2, vnikx, work, iwork)
    call dbspvn(t, 2, 2, 0, 1.5d0, 2, vnikx, work, iwork)
    call dbspvn(t, 2, 2, 3, 1.5d0, 2, vnikx, work, iwork)
    call dbspvn(t, 2, 2, 1, 0.5d0, 2, vnikx, work, iwork)
    call dbspvn(t, 2, 2, 1, 2.5d0, 2, vnikx, work, iwork)
  end subroutine

  subroutine intervals
    double precision :: xt(50), probe(8)
    integer :: sizes(4), s, n, a, b, ilo, ileft, mflag, m, knots
    sizes = [1, 2, 3, 50]
    do knots = 1, 2
      do s = 1, size(sizes)
        n = sizes(s)
        if (knots == 1) then
          xt(1:n) = [(dble(m), m=1, n)]
        else
          xt(1:n) = [(dble((m + 1)/2), m=1, n)]
        end if
        probe = [xt(1) - 1, xt(1), xt(1) + 0.5d0, xt((n + 1)/2), xt(max(n - 1, 1)), &
                 xt(n) - 0.5d0, xt(n), xt(n) + 1]
        do a = 1, size(probe)
          do b = 1, size(probe)
            ilo = 1
            call dintrv(xt, n, probe(a), ilo, ileft, mflag)
            call dintrv(xt, n, probe(b), ilo, ileft, mflag)
          end do
        end do
      end do
    end do
  end subroutine

  subroutine gammas
    double precision :: z(20), r, dgamln
    integer :: m
    z = [0d0, -1d0, tiny(1d0), 1d-10, 0.5d0, 1d0, 2d0, 3d0, 22d0, 23d0, 99d0, &
         100d0, 100.5d0, 101d0, nearest(101d0, 1d0), 102d0, 1d18, 1d300, 7.5d0, 101.5d0]
    do m = 1, size(z)
      r = dgamln(z(m), ierr)
      r = dgamln(z(m), ierr)
    end do
  end subroutine

  subroutine saved
    integer :: which, old, j4save
    do which = 1, 9
      old = j4save(which, 0, .false.)
    end do
    do which = 9, 1, -1
      old = j4save(which, merge(1, 0, which == 2), .true.)
      old = j4save(which, 7, .false.)
    end do
  end subroutine

end program
