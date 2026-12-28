! Modernized SLATEC DBSPVN and DINTRV. Same arithmetic order as original/.
module bsplines
  use, intrinsic :: iso_fortran_env, only: dp => real64
  implicit none

contains

  subroutine dbspvn(t, jhigh, k, index, x, ileft, vnikx, work, iwork)
    real(dp), intent(in) :: t(*), x
    integer, intent(in) :: jhigh, k, index, ileft
    real(dp), intent(inout) :: vnikx(*), work(*)
    integer, intent(inout) :: iwork
    real(dp) :: vm, vmprev
    integer :: imjp1, ipj, jp1, jp1ml, l

    if (k < 1) then
      call xermsg('SLATEC', 'DBSPVN', 'K DOES NOT SATISFY K.GE.1', 2, 1)
      return
    end if
    if (jhigh > k .or. jhigh < 1) then
      call xermsg('SLATEC', 'DBSPVN', 'JHIGH DOES NOT SATISFY 1.LE.JHIGH.LE.K', 2, 1)
      return
    end if
    if (index < 1 .or. index > 2) then
      call xermsg('SLATEC', 'DBSPVN', 'INDEX IS NOT 1 OR 2', 2, 1)
      return
    end if
    if (x < t(ileft) .or. x > t(ileft + 1)) then
      call xermsg('SLATEC', 'DBSPVN', 'X DOES NOT SATISFY T(ILEFT).LE.X.LE.T(ILEFT+1)', 2, 1)
      return
    end if
    if (index == 1) then
      iwork = 1
      vnikx(1) = 1.0_dp
      if (iwork >= jhigh) return
    end if

    ! work(i) = deltap(i), work(k+i) = deltam(i)
    do
      ipj = ileft + iwork
      work(iwork) = t(ipj) - x
      imjp1 = ileft - iwork + 1
      work(k + iwork) = x - t(imjp1)
      vmprev = 0.0_dp
      jp1 = iwork + 1
      do l = 1, iwork
        jp1ml = jp1 - l
        vm = vnikx(l)/(work(l) + work(k + jp1ml))
        vnikx(l) = vm*work(l) + vmprev
        vmprev = vm*work(k + jp1ml)
      end do
      vnikx(jp1) = vmprev
      iwork = jp1
      if (iwork >= jhigh) exit
    end do
  end subroutine

  subroutine dintrv(xt, lxt, x, ilo, ileft, mflag)
    real(dp), intent(in) :: xt(*), x
    integer, intent(in) :: lxt
    integer, intent(inout) :: ilo
    integer, intent(out) :: ileft, mflag
    integer :: ihi, istep, middle

    ihi = ilo + 1
    if (ihi >= lxt) then
      if (x >= xt(lxt)) then
        mflag = 1
        ileft = lxt
        return
      end if
      if (lxt <= 1) then
        mflag = -1
        ileft = 1
        return
      end if
      ilo = lxt - 1
      ihi = lxt
    end if

    ! find a bracket xt(ilo) <= x < xt(ihi)
    bracket: block
      if (x >= xt(ihi)) then
        istep = 1
        do
          ilo = ihi
          ihi = ilo + istep
          if (ihi >= lxt) exit
          if (x < xt(ihi)) exit bracket
          istep = istep*2
        end do
        if (x >= xt(lxt)) then
          mflag = 1
          ileft = lxt
          return
        end if
        ihi = lxt
      else
        if (x >= xt(ilo)) then
          mflag = 0
          ileft = ilo
          return
        end if
        istep = 1
        do
          ihi = ilo
          ilo = ihi - istep
          if (ilo <= 1) exit
          if (x >= xt(ilo)) exit bracket
          istep = istep*2
        end do
        ilo = 1
        if (x < xt(1)) then
          mflag = -1
          ileft = 1
          return
        end if
      end if
    end block bracket

    ! narrow the bracket
    do
      middle = (ilo + ihi)/2
      if (middle == ilo) exit
      if (x < xt(middle)) then
        ihi = middle
      else
        ilo = middle
      end if
    end do
    mflag = 0
    ileft = ilo
  end subroutine

end module
