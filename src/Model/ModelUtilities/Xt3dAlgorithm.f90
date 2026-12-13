!
! -- Mathematical core of the XT3D method.
!
module Xt3dAlgorithmModule

  use KindModule, only: DP, I4B
  use ConstantsModule, only: DPREC, DONE
  implicit none

  ! -- Alignment thresholds for the omega weights. The alignment of a
  !    connection with a direction is the cosine of the angle between them.
  !    A connection whose alignment c is below DALIGNFADE has its weight
  !    scaled by (c / DALIGNFADE)**2, so it goes to zero faster than c.
  !    A direction whose best-aligned connection has alignment c below
  !    DALIGNATTEN has its estimate scaled by (c / DALIGNATTEN)**2, so it
  !    goes to zero instead of growing like 1 / c.
  real(DP), parameter :: DALIGNFADE = 1.0d-3 !< alignment where weights fade out
  real(DP), parameter :: DALIGNATTEN = 1.0d-1 !< alignment where directions fade out

contains

  !> @brief Compute the "conductances" in the normal-flux expression for an
  !! interface (modflow-usg version).  The cell on one side of the interface is
  !! "cell 0", and the one on the other side is "cell 1".
  !!
  !! nnbrmx = maximum number of neighbors allowed for a cell.
  !! nnbr0 = number of neighbors (local connections) for cell 0.
  !! inbr0 = array with the list of neighbors for cell 0.
  !! il01 = local node number of cell 1 with respect to cell 0.
  !! vc0 = array of connection unit-vectors for cell 0 with its neighbors.
  !! vn0 = array of unit normal vectors for cell 0's interfaces.
  !! dl0 = array of lengths contributed by cell 0 to its connections with its
  !!    neighbors.
  !! dl0n = array of lengths contributed by cell 0's neighbors to their
  !!    connections with cell 0.
  !! ck0 = conductivity tensor for cell 0.
  !! nnbr1 = number of neighbors (local connections) for cell 1.
  !! inbr1 = array with the list of neighbors for cell 1.
  !! il10 = local node number of cell 0 with respect to cell 1.
  !! vc1 = array of connection unit-vectors for cell 1 with its neighbors.
  !! vn1 = array of unit normal vectors for cell 1's interfaces.
  !! dl1 = array of lengths contributed by cell 1 to its connections with its
  !!    neighbors.
  !! dl1n = array of lengths contributed by cell 1's neighbors to their
  !!    connections with cell 1.
  !! ck1 = conductivity tensor for cell1.
  !! ar01 = area of interface (0,1).
  !! ar10 = area of interface (1,0).
  !! chat01 = "conductance" for connection (0,1).
  !! chati0 = array of "conductances" for connections of cell 0.
  !!    (zero for connection with cell 1, as this connection is
  !!    already covered by chat01.)
  !! chat1j = array of "conductances" for connections of cell 1.
  !!    (zero for connection with cell 0., as this connection is
  !!    already covered by chat01.)
  !<
  subroutine qconds(nnbrmx, nnbr0, inbr0, il01, vc0, vn0, dl0, dl0n, ck0, &
                    nnbr1, inbr1, il10, vc1, vn1, dl1, dl1n, ck1, ar01, ar10, &
                    allhc0, allhc1, chat01, chati0, chat1j)
    ! -- dummy
    integer(I4B) :: nnbrmx
    integer(I4B) :: nnbr0
    integer(I4B), dimension(nnbrmx) :: inbr0
    integer(I4B) :: il01
    real(DP), dimension(nnbrmx, 3) :: vc0
    real(DP), dimension(nnbrmx, 3) :: vn0
    real(DP), dimension(nnbrmx) :: dl0
    real(DP), dimension(nnbrmx) :: dl0n
    real(DP), dimension(3, 3) :: ck0
    integer(I4B) :: nnbr1
    integer(I4B), dimension(nnbrmx) :: inbr1
    integer(I4B) :: il10
    real(DP), dimension(nnbrmx) :: vc1
    real(DP), dimension(nnbrmx) :: vn1
    real(DP), dimension(nnbrmx) :: dl1
    real(DP), dimension(nnbrmx) :: dl1n
    real(DP), dimension(3, 3) :: ck1
    real(DP) :: ar01
    real(DP) :: ar10
    logical :: allhc0
    logical :: allhc1
    real(DP) :: chat01
    real(DP), dimension(nnbrmx) :: chati0
    real(DP), dimension(nnbrmx) :: chat1j
    ! -- local
    integer(I4B) :: i1
    integer(I4B) :: i
    real(DP) :: ahat0
    real(DP) :: ahat1
    real(DP) :: wght1
    real(DP) :: wght0
    real(DP), dimension(nnbrmx) :: bhat0
    real(DP), dimension(nnbrmx) :: bhat1
    real(DP) :: denom
    !
    ! -- Set the global cell number for cell 1, as found in the neighbor list
    !    for cell 0.  It is assumed that cells 0 and 1 are both active, or else
    !    this subroutine would not have been called.
    i1 = inbr0(il01)
    !
    ! -- If area ar01 is zero (in which case ar10 is also zero, since this can
    !    only happen here in the case of Newton), then the "conductances" are
    !    all zero.
    if (ar01 .eq. 0d0) then
      chat01 = 0d0
      do i = 1, nnbrmx
        chati0(i) = 0d0
        chat1j(i) = 0d0
      end do
      ! -- Else compute "conductances."
    else
      ! -- Compute contributions from cell 0.
      call abhats(nnbrmx, nnbr0, inbr0, il01, vc0, vn0, dl0, dl0n, ck0, &
                  allhc0, ar01, ahat0, bhat0)
      ! -- Compute contributions from cell 1.
      call abhats(nnbrmx, nnbr1, inbr1, il10, vc1, vn1, dl1, dl1n, ck1, &
                  allhc1, ar10, ahat1, bhat1)
      ! -- Compute "conductances" based on the two flux estimates.
      denom = (ahat0 + ahat1)
      if (abs(denom) > DPREC) then
        wght1 = ahat0 / (ahat0 + ahat1)
      else
        wght1 = DONE
      end if
      wght0 = 1d0 - wght1
      chat01 = wght1 * ahat1
      do i = 1, nnbrmx
        chati0(i) = wght0 * bhat0(i)
        chat1j(i) = wght1 * bhat1(i)
      end do
    end if
  end subroutine qconds

  !> @brief Compute "ahat" and "bhat" coefficients for one side of an interface
  !!
  !! The flow through the interface, as estimated from the cell, is
  !!
  !!    ahat * (hface - h0) + sum over il of bhat(il) * (h(il) - h0)
  !!
  !! It is the area times the component, normal to the interface, of the
  !! product of the conductivity tensor and the gradient from xt3d_gradient.
  !<
  subroutine abhats(nnbrmx, nnbr, inbr, il01, vc, vn, dl0, dln, ck, &
                    allhc, ar01, ahat, bhat)
    ! -- dummy
    integer(I4B) :: nnbrmx
    integer(I4B) :: nnbr
    integer(I4B), dimension(nnbrmx) :: inbr
    integer(I4B) :: il01
    real(DP), dimension(nnbrmx, 3) :: vc
    real(DP), dimension(nnbrmx, 3) :: vn
    real(DP), dimension(nnbrmx) :: dl0
    real(DP), dimension(nnbrmx) :: dln
    real(DP), dimension(3, 3) :: ck
    logical :: allhc
    real(DP) :: ar01
    real(DP) :: ahat
    real(DP), dimension(nnbrmx) :: bhat
    ! -- local
    real(DP), dimension(3) :: gface
    real(DP), dimension(3, nnbrmx) :: gnbr
    real(DP), dimension(3) :: vnk
    integer(I4B) :: il
    !
    ! -- Gradient in the cell; depends on geometry only.
    call xt3d_gradient(nnbrmx, nnbr, inbr, il01, vc, dl0, dln, allhc, &
                       gface, gnbr)
    !
    ! -- Area times the interface normal times the conductivity tensor.
    vnk = ar01 * matmul(vn(il01, :), ck)
    !
    ahat = dot_product(vnk, gface)
    bhat = 0d0
    do il = 1, nnbr
      bhat(il) = dot_product(vnk, gnbr(:, il))
    end do
  end subroutine abhats

  !> @brief Compute the coefficients of the gradient in a cell near one of its
  !! interfaces
  !!
  !! The gradient of h (or any other variable) in cell 0 near the interface
  !! with neighbor il01, in model coordinates, is
  !!
  !!    grad h = gface * (hface - h0) + sum over il of gnbr(:, il) * (h(il) - h0)
  !!
  !! where hface is the value at the interface. The coefficients depend only
  !! on the connection geometry and on which neighbors are active, not on the
  !! conductivity or the interface area. The two cells that share an interface
  !! each have their own gradient; qconds combines them.
  !!
  !! gnbr is zero for neighbor il01 and for inactive neighbors.
  !<
  subroutine xt3d_gradient(nnbrmx, nnbr, inbr, il01, vc, dl0, dln, allhc, &
                           gface, gnbr)
    ! -- dummy
    integer(I4B), intent(in) :: nnbrmx !< maximum number of neighbors allowed for a cell
    integer(I4B), intent(in) :: nnbr !< number of neighbors of the cell
    integer(I4B), dimension(nnbrmx), intent(in) :: inbr !< neighbors of the cell (0 if inactive)
    integer(I4B), intent(in) :: il01 !< local number of the neighbor across the interface
    real(DP), dimension(nnbrmx, 3), intent(in) :: vc !< connection unit-vectors
    real(DP), dimension(nnbrmx), intent(in) :: dl0 !< lengths contributed by the cell to its connections
    real(DP), dimension(nnbrmx), intent(in) :: dln !< lengths contributed by the neighbors
    logical, intent(in) :: allhc !< true if all connections are horizontal
    real(DP), dimension(3), intent(out) :: gface !< coefficient of (hface - h0)
    real(DP), dimension(3, nnbrmx), intent(out) :: gnbr !< coefficients of (h(il) - h0)
    ! -- local
    logical :: iscomp
    real(DP), dimension(nnbrmx, 3) :: vccde
    real(DP), dimension(3, 3) :: rmat
    real(DP), dimension(nnbrmx) :: bd
    real(DP), dimension(nnbrmx) :: be
    real(DP) :: betad
    real(DP) :: betae
    integer(I4B) :: iml0
    integer(I4B) :: il
    real(DP) :: acd
    real(DP) :: add
    real(DP) :: aed
    real(DP) :: ace
    real(DP) :: aee
    real(DP) :: ade
    real(DP) :: determ
    real(DP) :: oodet
    real(DP) :: alphad
    real(DP) :: alphae
    !
    gnbr = 0d0
    !
    ! -- Determine the basis vectors for local "(c, d, e)" coordinates
    !    associated with the connection between cells 0 and 1, and set the
    !    rotation matrix that transforms vectors from model coordinates to
    !    (c, d, e) coordinates.  (If no active connection is found that has a
    !    non-negligible component perpendicular to the primary connection,
    !    ilmo=0 is returned.)
    call getrot(nnbrmx, nnbr, inbr, vc, il01, rmat, iml0)
    !
    ! -- If no active connection with a non-negligible perpendicular
    !    component, assume no perpendicular gradient and base gradient solely
    !    on the primary connection.  Otherwise, proceed with basing weights on
    !    information from neighboring connections.
    if (iml0 .eq. 0) then
      gface = rmat(:, 1) / dl0(il01)
      return
    end if
    !
    ! -- Transform local connection unit-vectors from model coordinates to
    !    "(c, d, e)" coordinates associated with the connection between cells
    !    0 and 1.
    call tranvc(nnbrmx, nnbr, rmat, vc, vccde)
    !
    ! -- Get "a" and "b" weights for first perpendicular direction.
    call abwts(nnbrmx, nnbr, inbr, il01, 2, vccde, &
               dl0, dln, acd, add, aed, bd)
    !
    ! -- If all neighboring connections are user-designated as horizontal, or
    !    if none have a non-negligible component in the second perpendicular
    !    direction, assume zero gradient in the second perpendicular direction.
    !    Otherwise, get "a" and "b" weights for second perpendicular direction
    !    based on neighboring connections.
    iscomp = .false.
    if (.not. allhc) then
      do il = 1, nnbr
        if ((il == il01) .or. (inbr(il) == 0)) then
          cycle
        else if (dabs(vccde(il, 3)) > 1d-10) then
          iscomp = .true.
          exit
        end if
      end do
    end if
    if (iscomp) then
      call abwts(nnbrmx, nnbr, inbr, il01, 3, vccde, &
                 dl0, dln, ace, aee, ade, be)
    else
      ace = 0d0
      aee = 1d0
      ade = 0d0
      be = 0d0
    end if
    !
    ! -- Compute alpha coefficients and the coefficient for the interface.
    determ = add * aee - ade * aed
    oodet = 1d0 / determ
    alphad = (acd * aee - ace * aed) * oodet
    alphae = (ace * add - acd * ade) * oodet
    gface = (rmat(:, 1) - alphad * rmat(:, 2) - alphae * rmat(:, 3)) / dl0(il01)
    !
    ! -- Compute beta coefficients and the coefficients for the neighbors.
    do il = 1, nnbr
      ! -- If this is connection (0,1) or inactive, skip.
      if ((il == il01) .or. (inbr(il) == 0)) cycle
      betad = (bd(il) * aee - be(il) * aed) * oodet
      betae = (be(il) * add - bd(il) * ade) * oodet
      gnbr(:, il) = (betad * rmat(:, 2) + betae * rmat(:, 3)) &
                    / (dl0(il) + dln(il))
    end do
  end subroutine xt3d_gradient

  !> @brief Compute the matrix that rotates the model-coordinate axes to the
  !! "(c, d, e)-coordinate" axes associated with a connection.
  !!
  !! This is also the matrix that transforms the components of a vector
  !! from (c, d, e) coordinates to model coordinates.  [Its transpose
  !! transforms from model to (c, d, e) coordinates.]
  !!
  !!    vcc = unit vector for the primary connection, in model coordinates.
  !!    vcd = unit vector for the first perpendicular direction, in model
  !!       coordinates.
  !!    vce = unit vector for the second perpendicular direction, in model
  !!       coordinates.
  !!    vcmax = unit vector for the connection with the maximum component
  !!       perpendicular to the primary connection, in model coordinates.
  !!    rmat = rotation matrix from model to (c, d, e) coordinates.
  !<
  subroutine getrot(nnbrmx, nnbr, inbr, vc, il01, rmat, iml0)
    ! -- dummy
    integer(I4B) :: nnbrmx
    integer(I4B) :: nnbr
    integer(I4B), dimension(nnbrmx) :: inbr
    real(DP), dimension(nnbrmx, 3) :: vc
    integer(I4B) :: il01
    real(DP), dimension(3, 3) :: rmat
    integer(I4B) :: iml0
    ! -- local
    real(DP), dimension(3) :: vcc
    real(DP), dimension(3) :: vcd
    real(DP), dimension(3) :: vce
    real(DP), dimension(3) :: vcmax
    integer(I4B) :: il
    real(DP) :: acmpmn
    real(DP) :: cmp
    real(DP) :: acmp
    real(DP) :: cmpmn
    !
    ! -- Set vcc.
    vcc(:) = vc(il01, :)
    !
    ! -- Set vcmax. (If no connection has a perpendicular component greater
    !    than some tiny threshold, return with iml0=0 and the first column of
    !    rmat set to vcc -- the other columns are not needed.)
    acmpmn = 1d0 - 1d-10
    iml0 = 0
    do il = 1, nnbr
      if ((il .eq. il01) .or. (inbr(il) .eq. 0)) then
        cycle
      else
        cmp = dot_product(vc(il, :), vcc)
        acmp = dabs(cmp)
        if (acmp .lt. acmpmn) then
          cmpmn = cmp
          acmpmn = acmp
          iml0 = il
        end if
      end if
    end do
    if (iml0 == 0) then
      rmat(:, 1) = vcc(:)
      goto 999
    else
      vcmax(:) = vc(iml0, :)
    end if
    !
    ! -- Set the first perpendicular direction as the direction that is coplanar
    !    with vcc and vcmax and perpendicular to vcc.
    vcd = vcmax - cmpmn * vcc
    vcd = vcd / dsqrt(1d0 - cmpmn * cmpmn)
    !
    ! -- Set the second perpendicular direction as the cross product of the
    !    primary and first-perpendicular directions.
    vce(1) = vcc(2) * vcd(3) - vcc(3) * vcd(2)
    vce(2) = vcc(3) * vcd(1) - vcc(1) * vcd(3)
    vce(3) = vcc(1) * vcd(2) - vcc(2) * vcd(1)
    !
    ! -- Set the rotation matrix as the matrix with vcc, vcd, and vce as its
    !    columns.
    rmat(:, 1) = vcc(:)
    rmat(:, 2) = vcd(:)
    rmat(:, 3) = vce(:)
    !
    ! -- Return
999 return
  end subroutine getrot

  !> @brief Transform local connection unit-vectors from model coordinates to
  !! "(c, d, e)" coordinates associated with a connection.
  !!
  !! nnbrs = number of neighbors (local connections)
  !! rmat = rotation matrix from (c, d, e) to model coordinates.
  !! vc = array of connection unit-vectors with respect to model coordinates.
  !! vccde = array of connection unit-vectors with respect to (c, d, e)
  !!         coordinates.
  subroutine tranvc(nnbrmx, nnbrs, rmat, vc, vccde)
    ! -- dummy
    integer(I4B) :: nnbrmx
    integer(I4B) :: nnbrs
    real(DP), dimension(3, 3) :: rmat
    real(DP), dimension(nnbrmx, 3) :: vc
    real(DP), dimension(nnbrmx, 3) :: vccde
    ! -- local
    integer(I4B) :: il
    !
    ! -- Loop over the local connections, transforming the unit vectors.
    !    Note that we are multiplying by the transpose of the rotation matrix
    !    so that the transformation is from model to (c, d, e) coordinates.
    do il = 1, nnbrs
      vccde(il, :) = matmul(transpose(rmat), vc(il, :))
    end do
  end subroutine tranvc

  !> @brief Compute "a" and "b" weights for the local connections with respect
  !! to the perpendicular direction of primary interest.
  !!
  !! nde1 = number that indicates the perpendicular direction of primary
  !!        interest on this call: "d" (2) or "e" (3).
  !! vccde = array of connection unit-vectors with respect to (c, d, e)
  !!         coordinates.
  !! bd = array of "b" weights.
  !! aed = "a" weight that goes on the matrix side of the 2x2 problem.
  !! acd = "a" weight that goes on the right-hand side of the 2x2 problem.
  !<
  subroutine abwts(nnbrmx, nnbr, inbr, il01, nde1, vccde, &
                   dl0, dln, acd, add, aed, bd)
    ! -- dummy
    integer(I4B) :: nnbrmx
    integer(I4B) :: nnbr
    integer(I4B), dimension(nnbrmx) :: inbr
    integer(I4B) :: il01
    integer(I4B) :: nde1
    real(DP), dimension(nnbrmx, 3) :: vccde
    real(DP), dimension(nnbrmx) :: dl0
    real(DP), dimension(nnbrmx) :: dln
    real(DP) :: acd
    real(DP) :: add
    real(DP) :: aed
    real(DP), dimension(nnbrmx) :: bd
    ! -- local
    integer(I4B) :: nde2
    integer(I4B) :: il
    real(DP) :: vcmx
    real(DP) :: dlm
    real(DP) :: cosang
    real(DP) :: dl4wt
    real(DP) :: fact
    real(DP) :: dsum
    real(DP) :: oodsum
    real(DP) :: fatten
    real(DP), dimension(nnbrmx) :: omwt
    !
    ! -- Set the perpendicular direction of secondary interest.
    nde2 = 5 - nde1
    !
    ! -- Begin computing "omega" weights.
    omwt = 0d0
    dsum = 0d0
    vcmx = 0d0
    do il = 1, nnbr
      ! -- If this is connection (0,1) or inactive, skip.
      if ((il .eq. il01) .or. (inbr(il) .eq. 0)) cycle
      vcmx = max(dabs(vccde(il, nde1)), vcmx)
      dlm = 5d-1 * (dl0(il) + dln(il))
      ! -- Distance-based weighting.  dl4wt is the distance between the point
      !    supplying the gradient information and the point at which the flux is
      !    being estimated. Could be coded as a special case of resistance-based
      !    weighting (by setting the conductivity matrix to be the identity
      !    matrix), but this is more efficient.
      cosang = vccde(il, 1)
      dl4wt = dsqrt(dlm * dlm + dl0(il01) * dl0(il01) &
                    - 2d0 * dlm * dl0(il01) * cosang)
      omwt(il) = dabs(vccde(il, nde1)) * dl4wt
      dsum = dsum + omwt(il)
    end do
    !
    ! -- Finish computing non-normalized "omega" weights.  [Add a tiny bit to
    !    dsum so that the normalized omega weight later evaluates to
    !    (essentially) 1 in the case of a single relevant connection, avoiding
    !    0/0.]
    dsum = dsum + 1d-10 * dsum
    do il = 1, nnbr
      ! -- If this is connection (0,1) or inactive, skip.
      if ((il .eq. il01) .or. (inbr(il) .eq. 0)) cycle
      fact = dsum - omwt(il)
      omwt(il) = fact * dabs(vccde(il, nde1))
      ! -- Fade out connections that are almost perpendicular to the
      !    direction, so that their weight goes to zero faster than their
      !    alignment (with a single well-aligned connection the factor above
      !    does not ensure this).
      omwt(il) = omwt(il) * min(1d0, dabs(vccde(il, nde1)) / DALIGNFADE)**2
    end do
    !
    ! -- Compute "b" weights.
    bd = 0d0
    dsum = 0d0
    do il = 1, nnbr
      ! -- If this is connection (0,1) or inactive, skip.
      if ((il .eq. il01) .or. (inbr(il) .eq. 0)) cycle
      bd(il) = omwt(il) * sign(1d0, vccde(il, nde1))
      dsum = dsum + omwt(il) * dabs(vccde(il, nde1))
    end do
    !
    oodsum = 1d0 / dsum
    do il = 1, nnbr
      ! -- If this is connection (0,1) or inactive, skip.
      if ((il .eq. il01) .or. (inbr(il) .eq. 0)) cycle
      bd(il) = bd(il) * oodsum
    end do
    !
    ! -- Compute "a" weights.
    add = 1d0
    acd = 0d0
    aed = 0d0
    do il = 1, nnbr
      ! -- If this is connection (0,1) or inactive, skip.
      if ((il .eq. il01) .or. (inbr(il) .eq. 0)) cycle
      acd = acd + bd(il) * vccde(il, 1)
      aed = aed + bd(il) * vccde(il, nde2)
    end do
    !
    ! -- Attenuate a direction in which no connection is well aligned, so
    !    that the estimate goes to zero instead of growing like one over the
    !    alignment of the best connection.
    if (vcmx .lt. DALIGNATTEN) then
      fatten = (vcmx / DALIGNATTEN)**2
      acd = acd * fatten
      aed = aed * fatten
      bd = bd * fatten
    end if
    !
  end subroutine abwts

end module Xt3dAlgorithmModule
