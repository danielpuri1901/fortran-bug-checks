! Modernized SLATEC extended-range arithmetic: DXSET, DXADD, DXADJ, DXRED,
! DXC210, DXCON. Same arithmetic order as original/. COMMON is now module state.
module extended_range
  use, intrinsic :: iso_fortran_env, only: dp => real64
  implicit none
  ! was COMMON /DXBLK1/
  integer :: nbitsf = 0
  ! was COMMON /DXBLK2/
  real(dp) :: radix = 0, radixl = 0, rad2l = 0, dlg10r = 0
  integer :: l = 0, l2 = 0, kmax = 0
  ! was COMMON /DXBLK3/
  integer :: nlg102 = 0, mlg102 = 0, lg102(21) = 0

contains

  subroutine dxset(irad, nradpl, dzero, nbits, ierror)
    integer, intent(in) :: irad, nradpl, nbits
    real(dp), intent(in) :: dzero
    integer, intent(out) :: ierror
    integer, external :: i1mach
    ! First 60 digits of log10(2), in radix 1000.
    integer, parameter :: log102(20) = [301, 29, 995, 663, 981, 195, 213, 738, 894, 724, &
                                        493, 26, 768, 189, 881, 462, 108, 541, 310, 428]
    integer, save :: iflag = 0
    integer :: lgtemp(20)
    integer :: iradx, nrdplc, iminex, imaxex, nbitsx, log2r, lx, nb, np1, ic, it, i, ii, j, k, kk, lg102x
    real(dp) :: dzerox

    ierror = 0
    if (iflag /= 0) return
    iradx = irad
    nrdplc = nradpl
    dzerox = dzero
    iminex = 0
    imaxex = 0
    nbitsx = nbits
    if (iradx == 0) iradx = i1mach(10)
    if (nrdplc == 0) nrdplc = i1mach(14)
    if (dzerox == 0.0_dp) iminex = i1mach(15)
    if (dzerox == 0.0_dp) imaxex = i1mach(16)
    if (nbitsx == 0) nbitsx = i1mach(8)
    if (iradx /= 2 .and. iradx /= 4 .and. iradx /= 8 .and. iradx /= 16) then
      call xermsg('SLATEC', 'DXSET', 'IMPROPER VALUE OF IRAD', 201, 1)
      ierror = 201
      return
    end if
    log2r = 0
    if (iradx == 2) log2r = 1
    if (iradx == 4) log2r = 2
    if (iradx == 8) log2r = 3
    if (iradx == 16) log2r = 4
    nbitsf = log2r*nrdplc
    radix = iradx
    dlg10r = log10(radix)
    if (dzerox == 0.0_dp) then
      lx = min((1 - iminex)/2, (imaxex - 1)/2)
    else
      lx = 0.5_dp*log10(dzerox)/dlg10r
      ! radix**(2*l) must not overflow; reduce l by 1 for further protection
      lx = lx - 1
    end if
    l2 = 2*lx
    if (lx < 4) then
      call xermsg('SLATEC', 'DXSET', 'IMPROPER VALUE OF DZERO', 202, 1)
      ierror = 202
      return
    end if
    l = lx
    radixl = radix**l
    rad2l = radixl**2
    if (.not. (15 <= nbitsx .and. nbitsx <= 63)) then
      call xermsg('SLATEC', 'DXSET', 'IMPROPER VALUE OF NBITS', 203, 1)
      ierror = 203
      return
    end if
    kmax = 2**(nbitsx - 1) - l2
    nb = (nbitsx - 1)/2
    mlg102 = 2**nb
    if (.not. (1 <= nrdplc*log2r .and. nrdplc*log2r <= 120)) then
      call xermsg('SLATEC', 'DXSET', 'IMPROPER VALUE OF NRADPL', 204, 1)
      ierror = 204
      return
    end if
    nlg102 = nrdplc*log2r/nb + 3
    np1 = nlg102 + 1

    ! ic gets the integer part, lgtemp the fraction of log10(iradx), radix 1000
    ic = 0
    do ii = 1, 20
      i = 21 - ii
      it = log2r*log102(i) + ic
      ic = it/1000
      lgtemp(i) = mod(it, 1000)
    end do

    ! lg102 gets log10(iradx) in radix mlg102
    lg102(1) = ic
    do i = 2, np1
      lg102x = 0
      do j = 1, nb
        ic = 0
        do kk = 1, 20
          k = 21 - kk
          it = 2*lgtemp(k) + ic
          ic = it/1000
          lgtemp(k) = mod(it, 1000)
        end do
        lg102x = 2*lg102x + ic
      end do
      lg102(i) = lg102x
    end do

    if (nrdplc >= l) then
      call xermsg('SLATEC', 'DXSET', 'NRADPL .GE. L', 205, 1)
      ierror = 205
      return
    end if
    if (6*l > kmax) then
      call xermsg('SLATEC', 'DXSET', '6*L .GT. KMAX', 206, 1)
      ierror = 206
      return
    end if
    iflag = 1
  end subroutine

  subroutine dxadd(x, ix, y, iy, z, iz, ierror)
    real(dp), intent(in) :: x, y
    integer, intent(in) :: ix, iy
    real(dp), intent(inout) :: z
    integer, intent(inout) :: iz
    integer, intent(out) :: ierror
    real(dp) :: s, t
    integer :: i, i1, i2, is, j, shift, nmax, k

    ierror = 0
    sum: block
      if (x == 0.0_dp) then
        z = y
        iz = iy
        exit sum
      end if
      if (y == 0.0_dp) then
        z = x
        iz = ix
        exit sum
      end if
      if (.not. (ix >= 0 .and. iy >= 0) .and. .not. (ix < 0 .and. iy < 0) &
          .and. .not. (abs(ix) <= 6*l .and. abs(iy) <= 6*l)) then
        if (ix >= 0) then
          z = x
          iz = ix
        else
          z = y
          iz = iy
        end if
        exit sum
      end if
      i = ix - iy
      if (i == 0) then
        if (abs(x) > 1.0_dp .and. abs(y) > 1.0_dp) then
          s = x/radixl
          t = y/radixl
          z = s + t
          iz = ix + l
        else if (abs(x) < 1.0_dp .and. abs(y) < 1.0_dp) then
          s = x*radixl
          t = y*radixl
          z = s + t
          iz = ix - l
        else
          z = x + y
          iz = ix
        end if
        exit sum
      end if
      ! (s,is) is the operand with the larger auxiliary index, t the other one
      if (i < 0) then
        s = y
        is = iy
        t = x
      else
        s = x
        is = ix
        t = y
      end if
      i1 = abs(i)/l
      i2 = mod(abs(i), l)
      if (abs(t) >= radixl) then
        shift = 2
      else if (abs(t) >= 1.0_dp) then
        shift = 1
      else if (radixl*abs(t) >= 1.0_dp) then
        shift = 0
      else
        shift = -1
      end if
      do while (shift > 0 .and. i1 - shift < 0)
        shift = shift - 1
      end do
      j = i1 - shift
      select case (shift)
      case (2)
        t = t*radix**(-i2)/rad2l
      case (1)
        t = t*radix**(-i2)/radixl
      case (0)
        t = t*radix**(-i2)
      case default
        t = t*radix**(l - i2)
      end select
      ! t is shifted; now shift s left by the remaining j
      if (j /= 0) then
        if (abs(s) >= 1.0_dp) then
          nmax = 1
        else if (radixl*abs(s) >= 1.0_dp) then
          nmax = 2
        else
          nmax = 3
        end if
        if (abs(s) >= radixl .or. j > nmax) then
          z = s
          iz = is
          exit sum
        end if
        do k = 1, j
          s = s*radixl
        end do
      end if
      if (abs(s) > 1.0_dp .and. abs(t) > 1.0_dp) then
        s = s/radixl
        t = t/radixl
        z = s + t
        iz = is - j*l + l
      else if (abs(s) < 1.0_dp .and. abs(t) < 1.0_dp) then
        s = s*radixl
        t = t*radixl
        z = s + t
        iz = is - j*l - l
      else
        z = s + t
        iz = is - j*l
      end if
    end block sum
    call dxadj(z, iz, ierror)
  end subroutine

  subroutine dxadj(x, ix, ierror)
    real(dp), intent(inout) :: x
    integer, intent(inout) :: ix
    integer, intent(out) :: ierror

    ierror = 0
    if (x == 0.0_dp) then
      ix = 0
    else if (abs(x) >= 1.0_dp) then
      if (abs(x) >= radixl) then
        x = x/rad2l
        if (ix > 0) then
          if (ix > kmax - l2) then
            call overflow(ierror)
            return
          end if
        end if
        ix = ix + l2
        return
      end if
    else
      if (radixl*abs(x) < 1.0_dp) then
        x = x*rad2l
        if (ix < 0) then
          if (ix < -kmax + l2) then
            call overflow(ierror)
            return
          end if
        end if
        ix = ix - l2
        return
      end if
    end if
    if (abs(ix) > kmax) call overflow(ierror)
  end subroutine

  subroutine overflow(ierror)
    integer, intent(out) :: ierror
    call xermsg('SLATEC', 'DXADJ', 'overflow in auxiliary index', 207, 1)
    ierror = 207
  end subroutine

  subroutine dxred(x, ix, ierror)
    real(dp), intent(inout) :: x
    integer, intent(inout) :: ix
    integer, intent(out) :: ierror
    real(dp) :: xa
    integer :: ixa, ixa1, ixa2, i

    ierror = 0
    if (x == 0.0_dp) then
      ix = 0
      return
    end if
    xa = abs(x)
    if (ix /= 0) then
      ixa = abs(ix)
      ixa1 = ixa/l2
      ixa2 = mod(ixa, l2)
      if (ix < 0) then
        do while (.not. xa > 1.0_dp)
          xa = xa*rad2l
          ixa1 = ixa1 + 1
        end do
        xa = xa/radix**ixa2
        if (ixa1 /= 0) then
          do i = 1, ixa1
            if (xa < 1.0_dp) return
            xa = xa/rad2l
          end do
        end if
      else
        do while (.not. xa < 1.0_dp)
          xa = xa/rad2l
          ixa1 = ixa1 + 1
        end do
        xa = xa*radix**ixa2
        if (ixa1 /= 0) then
          do i = 1, ixa1
            if (xa > 1.0_dp) return
            xa = xa*rad2l
          end do
        end if
      end if
    end if
    if (xa > rad2l) return
    if (.not. xa > 1.0_dp) then
      if (rad2l*xa < 1.0_dp) return
    end if
    x = sign(xa, x)
    ix = 0
  end subroutine

  subroutine dxc210(k, z, j, ierror)
    integer, intent(in) :: k
    real(dp), intent(inout) :: z
    integer, intent(inout) :: j
    integer, intent(out) :: ierror
    integer :: m, ka, ka1, ka2, nm1, np1, it, ic, id, i, ii, ja

    ierror = 0
    if (k == 0) then
      j = 0
      z = 1.0_dp
      return
    end if
    m = mlg102
    ka = abs(k)
    ka1 = ka/m
    ka2 = mod(ka, m)
    if (ka1 >= m) then
      call xermsg('SLATEC', 'DXC210', 'K too large', 208, 1)
      ierror = 208
      return
    end if
    nm1 = nlg102 - 1
    np1 = nlg102 + 1
    it = ka2*lg102(np1)
    ic = it/m
    id = mod(it, m)
    z = id
    if (ka1 > 0) then
      do ii = 1, nm1
        i = np1 - ii
        it = ka2*lg102(i) + ka1*lg102(i + 1) + ic
        ic = it/m
        id = mod(it, m)
        z = z/m + id
      end do
      ja = ka*lg102(1) + ka1*lg102(2) + ic
    else
      do ii = 1, nm1
        i = np1 - ii
        it = ka2*lg102(i) + ic
        ic = it/m
        id = mod(it, m)
        z = z/m + id
      end do
      ja = ka*lg102(1) + ic
    end if
    z = z/m
    if (k > 0) then
      j = ja + 1
      z = 10.0_dp**(z - 1.0_dp)
    else
      j = -ja
      z = 10.0_dp**(-z)
    end if
  end subroutine

  subroutine dxcon(x, ix, ierror)
    real(dp), intent(inout) :: x
    integer, intent(inout) :: ix
    integer, intent(out) :: ierror
    integer, parameter :: ispace = 1
    real(dp) :: a, b, z
    integer :: itemp, icase, i, i1, j, j1, j2

    ierror = 0
    call dxred(x, ix, ierror)
    if (ierror /= 0) return
    if (ix == 0) return
    call dxadj(x, ix, ierror)
    if (ierror /= 0) return

    ! case 1: (x,ix) below radix**(-2l); case 2: above radix**(2l)
    itemp = 1
    icase = (3 + sign(itemp, ix))/2
    if (icase == 1) then
      if (.not. abs(x) < 1.0_dp) then
        x = x/radixl
        ix = ix + l
      end if
    else
      if (.not. abs(x) >= 1.0_dp) then
        x = x*radixl
        ix = ix - l
      end if
    end if
    i = log10(abs(x))/dlg10r
    a = radix**i
    if (icase == 1) then
      do while (.not. a <= radix*abs(x))
        i = i - 1
        a = a/radix
      end do
      do while (.not. abs(x) < a)
        i = i + 1
        a = a*radix
      end do
    else
      do while (.not. a <= abs(x))
        i = i - 1
        a = a/radix
      end do
      do while (.not. abs(x) < radix*a)
        i = i + 1
        a = a*radix
      end do
    end if
    itemp = ispace/dlg10r
    a = radix**itemp
    b = 10.0_dp**ispace
    do while (.not. a <= b)
      itemp = itemp - 1
      a = a/radix
    end do
    do while (.not. b < a*radix)
      itemp = itemp + 1
      a = a*radix
    end do
    if (itemp > 0) then
      i1 = i/itemp
      x = x*radix**(-i1*itemp)
      ix = ix + i1*itemp
      call dxc210(ix, z, j, ierror)
      if (ierror /= 0) return
      j1 = j/ispace
      j2 = j - j1*ispace
      x = x*z*10.0_dp**j2
      ix = j1*ispace
    else
      x = x*radix**(-i)
      ix = ix + i
      call dxc210(ix, z, j, ierror)
      if (ierror /= 0) return
      x = x*z
      ix = j
    end if
    if (icase == 1) then
      do while (.not. b*abs(x) >= 1.0_dp)
        x = x*b
        ix = ix - ispace
      end do
    else
      do while (.not. 10.0_dp*abs(x) < b)
        x = x/b
        ix = ix + ispace
      end do
    end if
  end subroutine

end module
