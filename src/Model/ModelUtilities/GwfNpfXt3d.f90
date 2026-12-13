!> @brief XT3D flow formulation for the NPF package
!!
!! Calculates the flow between cells with the gradient-based coefficients of
!! Xt3dModule. This module supplies what is specific to groundwater flow: the
!! flow areas, the choice of the upstream cell, the Newton terms, the
!! correction for horizontal flow barriers, and the reuse of coefficients.
!<
module GwfNpfXt3dModule
  use KindModule, only: DP, I4B
  use ConstantsModule, only: DZERO, DHALF, DONE, LENMEMPATH, &
                             C3D_VERTICAL, C3D_STAGGERED
  use MatrixBaseModule, only: MatrixBaseType
  use BaseDisModule, only: DisBaseType
  use Xt3dModule, only: Xt3dType, Xt3dConnectionType
  use GwfNpfFormulationModule, only: GwfNpfFormulationType, XT3D_FLOW
  use GwfConductanceUtilsModule, only: flow_area, staggered_thkfrac
  implicit none
  private
  public :: Xt3dFlowFormulationType

  !> @brief Flow formulation for the connections that use XT3D
  !<
  type, extends(GwfNpfFormulationType) :: Xt3dFlowFormulationType
    character(len=LENMEMPATH) :: memoryPath !< memory path, shared with the xt3d object
    type(Xt3dType), pointer :: xt3d => null() !< xt3d object
    class(DisBaseType), pointer :: dis => null() !< discretization object
    integer(I4B), pointer :: inewton => null() !< Newton flag
    integer(I4B), dimension(:), pointer, contiguous :: ibound => null() !< model ibound
    integer(I4B), dimension(:), pointer, contiguous :: icelltype => null() !< cell type (confined or unconfined)
    integer(I4B), dimension(:), pointer, contiguous :: iformulation => null() !< active formulation for each connection
    real(DP), dimension(:), pointer, contiguous :: sat => null() !< saturation (0. to 1.) for each cell
    real(DP), dimension(:), pointer, contiguous :: qsat => null() !< saturated flow saved for Newton
    integer(I4B), dimension(:), pointer, contiguous :: iallpc => null() !< indicates for each cell whether all connections processed by xt3d are permanently confined (0 no, 1 yes)
    logical, pointer :: lamatsaved => null() !< indicates whether amat has been saved for permanently confined connections
    integer(I4B), dimension(:), pointer, contiguous :: ichatsv => null() !< start of the saved coefficients in chatsv for each connection n-m with m > n
    real(DP), dimension(:), pointer, contiguous :: chatsv => null() !< coefficients chat01, chati0 and chat1j saved for each connection for the flow calculation
    logical, pointer :: lchatsaved => null() !< indicates whether fc has saved the coefficients in chatsv
    real(DP), dimension(:, :), pointer, contiguous :: cellinsv => null() !< k11, k22, k33, angle1-3, sat and ibound of each cell at the last fc
    integer(I4B), dimension(:), pointer, contiguous :: icellchg => null() !< nonzero if the inputs of the cell changed since the last fc
    integer(I4B), dimension(:), pointer, contiguous :: icondirty => null() !< 1 if the coefficients of the connections of the cell must be recomputed
  contains
    procedure :: ar => xt3d_flow_ar
    procedure :: fc => xt3d_flow_fc
    procedure :: fn => xt3d_flow_fn
    procedure :: cq => xt3d_flow_cq
    procedure :: da => xt3d_flow_da
    procedure :: update_pc
    procedure :: fc_hfb
    procedure :: cq_hfb
    procedure, private :: allocate_arrays
    procedure, private :: set_iallpc
    procedure, private :: skip_connection
    procedure, private :: saturated_areas
    procedure, private :: actual_areas
    procedure, private :: coefficient_areas
    procedure, private :: upstream_saturation
    procedure, private :: scale_newton
    procedure, private :: mark_changed
    procedure, private :: save_chat
    procedure, private :: get_chat
  end type Xt3dFlowFormulationType

contains

  !> @brief Set pointers, allocate, and precalculate the matrix terms for
  !! permanently confined connections
  !!
  !! Must be called after xt3d_ar.
  !<
  subroutine xt3d_flow_ar(this, xt3d, dis, ibound, icelltype, sat, &
                          iformulation, inewton)
    class(Xt3dFlowFormulationType) :: this
    type(Xt3dType), pointer, intent(in) :: xt3d !< xt3d object
    class(DisBaseType), pointer, intent(in) :: dis !< discretization object
    integer(I4B), dimension(:), pointer, contiguous, intent(in) :: ibound !< model ibound
    integer(I4B), dimension(:), pointer, contiguous, intent(in) :: icelltype !< cell type
    real(DP), dimension(:), pointer, contiguous, intent(in) :: sat !< cell saturation
    integer(I4B), dimension(:), pointer, contiguous, intent(in) :: iformulation !< active formulation for each connection
    integer(I4B), pointer, intent(in) :: inewton !< Newton flag

    this%memoryPath = xt3d%memoryPath
    this%xt3d => xt3d
    this%dis => dis
    this%ibound => ibound
    this%icelltype => icelltype
    this%sat => sat
    this%iformulation => iformulation
    this%inewton => inewton

    call this%allocate_arrays()
    call this%set_iallpc()
    call this%update_pc()

  end subroutine xt3d_flow_ar

  !> @brief Fill coefficients for the connections that use XT3D
  !<
  subroutine xt3d_flow_fc(this, kiter, matrix_sln, idxglo, rhs, hnew)
    class(Xt3dFlowFormulationType), intent(inout) :: this
    integer(I4B), intent(in) :: kiter !< outer iteration number
    class(MatrixBaseType), pointer, intent(inout) :: matrix_sln !< system matrix
    integer(I4B), dimension(:), intent(in) :: idxglo !< local to global connection map
    real(DP), dimension(:), intent(inout) :: rhs !< right-hand side vector
    real(DP), dimension(:), intent(inout) :: hnew !< new head values
    ! local
    type(Xt3dConnectionType) :: conn
    integer(I4B) :: n, m, il0
    real(DP) :: ar01, ar10

    ! The coefficients of a connection (before scaling by area with
    ! Newton) depend only on the conductivity, saturation and ibound of
    ! the two cells and their neighbors. Find the cells where these
    ! changed, so the saved coefficients can be reused for the other
    ! connections.
    call this%mark_changed()

    if (this%lamatsaved) call this%xt3d%xt3d_fc_pc(matrix_sln, idxglo)

    call this%xt3d%xt3d_init_conn(conn)
    do n = 1, this%dis%nodes
      if (this%ibound(n) == 0) cycle
      ! skip if all connections are permanently confined
      if (this%lamatsaved) then
        if (this%iallpc(n) == 1) cycle
      end if
      call this%xt3d%xt3d_set_cell(conn%cell0, n)
      do il0 = 1, conn%cell0%nnbr
        if (this%skip_connection(n, this%dis%con%ia(n) + il0)) cycle
        if (this%dis%con%mask(this%dis%con%ia(n) + il0) == 0) cycle
        call this%xt3d%xt3d_set_conn(conn, il0)
        m = conn%cell1%n

        ! Reuse the saved coefficients if nothing they depend on changed.
        ! Otherwise calculate them, and save them for reuse and for the
        ! flow calculation. With Newton these are the coefficients before
        ! the scaling by area below, which cq repeats.
        if (this%lchatsaved .and. this%icondirty(n) == 0 .and. &
            this%icondirty(m) == 0) then
          call this%get_chat(conn)
        else
          call this%coefficient_areas(conn, ar01, ar10)
          call this%xt3d%xt3d_calc_chat(conn, ar01, ar10)
          call this%save_chat(conn)
        end if

        ! If Newton, compute and save saturated flow, then scale
        ! conductance-like coefficients by the actual area.
        if (this%inewton /= 0) then
          this%qsat(conn%ii01) = DZERO
          call this%scale_newton(conn, hnew)
        end if

        call this%xt3d%xt3d_assemble(conn, matrix_sln, idxglo, rhs, hnew)
      end do
    end do

    ! The saved coefficients now belong to the latest saturations
    this%lchatsaved = .true.

  end subroutine xt3d_flow_fc

  !> @brief Fill Newton terms for the connections that use XT3D
  !<
  subroutine xt3d_flow_fn(this, kiter, matrix_sln, idxglo, rhs, hnew)
    use SmoothingModule, only: sQuadraticSaturationDerivative
    class(Xt3dFlowFormulationType), intent(inout) :: this
    integer(I4B), intent(in) :: kiter !< outer iteration number
    class(MatrixBaseType), pointer, intent(inout) :: matrix_sln !< system matrix
    integer(I4B), dimension(:), intent(in) :: idxglo !< local to global connection map
    real(DP), dimension(:), intent(inout) :: rhs !< right-hand side vector
    real(DP), dimension(:), intent(inout) :: hnew !< new head values
    ! local
    integer(I4B) :: n, m, ipos, isymcon, idiagn, idiagm, ihc
    integer(I4B) :: iups
    real(DP) :: topup, botup, derv, term

    do n = 1, this%dis%nodes
      if (this%ibound(n) == 0) cycle
      ! No Newton correction if amat saved (which implies no rhs option)
      ! and all connections for the cell are permanently confined.
      if (this%lamatsaved) then
        if (this%iallpc(n) == 1) cycle
      end if
      idiagn = this%dis%con%ia(n)
      do ipos = idiagn + 1, this%dis%con%ia(n + 1) - 1
        if (this%skip_connection(n, ipos)) cycle
        if (this%dis%con%mask(ipos) == 0) cycle
        m = this%dis%con%ja(ipos)

        ! No Newton terms for a vertical connection; its flow area is not
        ! scaled by the upstream saturation (see upstream_saturation)
        ihc = this%dis%con%ihc(this%dis%con%jas(ipos))
        if (ihc == C3D_VERTICAL) cycle

        ! Determine upstream node from the direction of the saturated
        ! xt3d flow (qsat > 0 is flow into n from m), consistent with
        ! upstream_saturation
        iups = m
        if (this%qsat(ipos) < DZERO) iups = n

        ! No Newton terms if upstream cell is confined and no rhs option
        if (this%icelltype(iups) == 0 .and. this%xt3d%ixt3d == 1) cycle

        ! Set the upstream top and bot, and then recalculate for a
        ! vertically staggered horizontal connection
        topup = this%dis%top(iups)
        botup = this%dis%bot(iups)
        if (ihc == C3D_STAGGERED) then
          topup = min(this%dis%top(n), this%dis%top(m))
          botup = max(this%dis%bot(n), this%dis%bot(m))
        end if

        ! Derivative term
        derv = sQuadraticSaturationDerivative(topup, botup, hnew(iups))
        term = this%qsat(ipos) * derv

        isymcon = this%dis%con%isym(ipos)
        idiagm = this%dis%con%ia(m)
        if (iups == n) then
          ! fill Jacobian for n being the upstream node
          call matrix_sln%add_value_pos(idxglo(idiagn), term)
          call matrix_sln%add_value_pos(idxglo(isymcon), -term)
        else
          ! fill Jacobian for m being the upstream node
          call matrix_sln%add_value_pos(idxglo(ipos), term)
          call matrix_sln%add_value_pos(idxglo(idiagm), -term)
        end if
        rhs(n) = rhs(n) + term * hnew(iups)
        rhs(m) = rhs(m) - term * hnew(iups)
      end do
    end do

  end subroutine xt3d_flow_fn

  !> @brief Calculate flows for the connections that use XT3D
  !<
  subroutine xt3d_flow_cq(this, hnew, flowja)
    class(Xt3dFlowFormulationType), intent(inout) :: this
    real(DP), dimension(:), intent(inout) :: hnew !< new head values
    real(DP), dimension(:), intent(inout) :: flowja !< flow between cells
    ! local
    type(Xt3dConnectionType) :: conn
    integer(I4B) :: n, il0
    real(DP) :: qnm
    real(DP) :: ar01, ar10
    real(DP) :: ar01pc, ar10pc
    logical :: lpc, lusesaved

    call this%xt3d%xt3d_init_conn(conn)
    do n = 1, this%dis%nodes
      if (this%ibound(n) == 0) cycle

      ! Connections of cell 0 that were formulated by update_pc
      lpc = .false.
      if (this%lamatsaved) lpc = (this%iallpc(n) == 1)

      call this%xt3d%xt3d_set_cell(conn%cell0, n)
      do il0 = 1, conn%cell0%nnbr
        if (this%skip_connection(n, this%dis%con%ia(n) + il0)) cycle
        call this%xt3d%xt3d_set_conn(conn, il0)
        call this%actual_areas(conn, ar01, ar10)

        ! Decide whether the coefficients saved during formulate apply.
        ! Masked connections are not formulated by this model. Coefficients
        ! from update_pc were calculated with saturated areas, so they
        ! are used only if those equal the areas found here.
        lusesaved = .false.
        if (this%dis%con%mask(conn%ii01) /= 0) then
          if (lpc) then
            call this%saturated_areas(conn, ar01pc, ar10pc)
            lusesaved = (ar01pc == ar01 .and. ar10pc == ar10)
          else
            lusesaved = this%lchatsaved
          end if
        end if

        if (lusesaved) then
          call this%get_chat(conn)
          ! With Newton, fc saved the coefficients before scaling
          ! them by the actual area; scale them the same way here.
          if (this%inewton /= 0 .and. .not. lpc) then
            call this%xt3d%xt3d_scale_chat(conn, ar01)
          end if
        else
          call this%xt3d%xt3d_calc_chat(conn, ar01, ar10)
        end if

        qnm = this%xt3d%xt3d_flow(conn, hnew)
        flowja(conn%ii01) = flowja(conn%ii01) + qnm
        flowja(conn%ii10) = flowja(conn%ii10) - qnm
      end do
    end do

  end subroutine xt3d_flow_cq

  !> @brief Precalculate the matrix terms for permanently confined connections
  !!
  !! Must be called again when the conductivity changes.
  !<
  subroutine update_pc(this)
    class(Xt3dFlowFormulationType) :: this
    ! local
    type(Xt3dConnectionType) :: conn
    integer(I4B) :: n, il0
    real(DP) :: ar01, ar10

    if (.not. this%lamatsaved) return

    call this%xt3d%xt3d_init_pc()
    call this%xt3d%xt3d_init_conn(conn)
    do n = 1, this%dis%nodes
      if (this%iallpc(n) == 0) cycle
      if (this%ibound(n) == 0) cycle
      call this%xt3d%xt3d_set_cell(conn%cell0, n)
      do il0 = 1, conn%cell0%nnbr
        if (this%skip_connection(n, this%dis%con%ia(n) + il0)) cycle
        if (this%dis%con%mask(this%dis%con%ia(n) + il0) == 0) cycle
        call this%xt3d%xt3d_set_conn(conn, il0)
        call this%saturated_areas(conn, ar01, ar10)
        call this%xt3d%xt3d_calc_chat(conn, ar01, ar10)
        call this%save_chat(conn)
        call this%xt3d%xt3d_assemble_pc(conn)
      end do
    end do

  end subroutine update_pc

  !> @brief Add the correction for a horizontal flow barrier to the matrix
  !<
  subroutine fc_hfb(this, matrix_sln, idxglo, rhs, hnew, n, m, condhfb)
    class(Xt3dFlowFormulationType) :: this
    class(MatrixBaseType), pointer :: matrix_sln !< system matrix
    integer(I4B), dimension(:), intent(in) :: idxglo !< local to global connection map
    real(DP), dimension(:), intent(inout) :: rhs !< right-hand side vector
    real(DP), dimension(:), intent(inout) :: hnew !< new head values
    integer(I4B), intent(in) :: n !< cell n
    integer(I4B), intent(in) :: m !< cell m
    real(DP), intent(in) :: condhfb !< barrier conductance, or minus the multiplier
    ! local
    type(Xt3dConnectionType) :: conn
    real(DP) :: ar01, ar10

    call this%xt3d%xt3d_init_conn(conn)
    call this%xt3d%xt3d_set_conn_nm(conn, n, m)
    call this%coefficient_areas(conn, ar01, ar10)
    call this%xt3d%xt3d_calc_chat(conn, ar01, ar10)
    call this%xt3d%xt3d_scale_chat(conn, hfb_factor(conn%chat01, condhfb))

    ! If Newton, add the correction to the saturated flow, then scale
    ! conductance-like coefficients by the actual area.
    ! fc selected the upstream cell from qsat before this
    ! correction was added. That is consistent only because the HFB
    ! correction reduces the magnitude of the flow and cannot reverse
    ! its sign; a future correction that could change the sign of
    ! qsat would require the upstream cell to be selected after all
    ! corrections are applied.
    if (this%inewton /= 0) call this%scale_newton(conn, hnew)

    call this%xt3d%xt3d_assemble(conn, matrix_sln, idxglo, rhs, hnew)

  end subroutine fc_hfb

  !> @brief Add the correction for a horizontal flow barrier to the flows
  !<
  subroutine cq_hfb(this, n, m, hnew, flowja, condhfb)
    class(Xt3dFlowFormulationType) :: this
    integer(I4B), intent(in) :: n !< cell n
    integer(I4B), intent(in) :: m !< cell m
    real(DP), dimension(:), intent(inout) :: hnew !< new head values
    real(DP), dimension(:), intent(inout) :: flowja !< flow between cells
    real(DP), intent(in) :: condhfb !< barrier conductance, or minus the multiplier
    ! local
    type(Xt3dConnectionType) :: conn
    real(DP) :: ar01, ar10
    real(DP) :: qnm

    call this%xt3d%xt3d_init_conn(conn)
    call this%xt3d%xt3d_set_conn_nm(conn, n, m)
    call this%coefficient_areas(conn, ar01, ar10)
    call this%xt3d%xt3d_calc_chat(conn, ar01, ar10)
    call this%xt3d%xt3d_scale_chat(conn, hfb_factor(conn%chat01, condhfb))
    qnm = this%xt3d%xt3d_flow(conn, hnew)

    ! If Newton, scale the flow by the actual area.
    if (this%inewton /= 0) then
      call this%actual_areas(conn, ar01, ar10)
      qnm = qnm * ar01
    end if

    flowja(conn%ii01) = flowja(conn%ii01) + qnm
    flowja(conn%ii10) = flowja(conn%ii10) - qnm

  end subroutine cq_hfb

  !> @brief Factor that turns the coefficients of a connection into the
  !! correction for a horizontal flow barrier
  !<
  function hfb_factor(chat01, condhfb) result(factor)
    real(DP), intent(in) :: chat01 !< coefficient for the connection
    real(DP), intent(in) :: condhfb !< barrier conductance, or minus the multiplier
    real(DP) :: factor !< factor for the coefficients

    if (condhfb > DZERO) then
      factor = -(chat01 / (chat01 + condhfb))
    else
      factor = condhfb
    end if

  end function hfb_factor

  !> @brief True if this formulation does not process the connection from n
  !!
  !! Each connection is processed once, from the cell with the lowest number.
  !! Connections with inactive cells and connections that use another
  !! formulation are skipped.
  !<
  function skip_connection(this, n, ipos) result(lskip)
    class(Xt3dFlowFormulationType), intent(in) :: this
    integer(I4B), intent(in) :: n !< cell number
    integer(I4B), intent(in) :: ipos !< position of the connection in ja
    logical :: lskip !< true if the connection must be skipped
    ! local
    integer(I4B) :: m

    m = this%dis%con%ja(ipos)
    lskip = m < n .or. this%ibound(m) == 0 .or. &
            this%iformulation(ipos) /= XT3D_FLOW

  end function skip_connection

  !> @brief Flow areas of a connection for fully saturated cells
  !!
  !! With Newton, the area of a horizontal connection is based on the mean
  !! thickness of the two cells. Otherwise each cell has its own area.
  !<
  subroutine saturated_areas(this, conn, ar01, ar10)
    class(Xt3dFlowFormulationType), intent(in) :: this
    type(Xt3dConnectionType), intent(in) :: conn !< connection
    real(DP), intent(out) :: ar01 !< area as seen from cell 0
    real(DP), intent(out) :: ar10 !< area as seen from cell 1
    ! local
    integer(I4B) :: ihc
    real(DP) :: hwva, thkn, thkm

    ihc = this%dis%con%ihc(conn%jjs01)
    hwva = this%dis%con%hwva(conn%jjs01)
    associate (topn => this%dis%top(conn%cell0%n), &
               botn => this%dis%bot(conn%cell0%n), &
               topm => this%dis%top(conn%cell1%n), &
               botm => this%dis%bot(conn%cell1%n))
      if (this%inewton /= 0 .and. ihc /= C3D_VERTICAL) then
        if (ihc == C3D_STAGGERED) then
          thkn = staggered_thkfrac(topn, botn, DONE, topm, botm)
          thkm = staggered_thkfrac(topm, botm, DONE, topn, botn)
        else
          thkn = topn - botn
          thkm = topm - botm
        end if
        ar01 = hwva * DHALF * (thkn + thkm)
        ar10 = ar01
      else
        ar01 = flow_area(ihc, hwva, topn, botn, DONE, topm, botm)
        ar10 = flow_area(ihc, hwva, topm, botm, DONE, topn, botn)
      end if
    end associate

  end subroutine saturated_areas

  !> @brief Flow areas of a connection for the current saturation
  !!
  !! With Newton, the saturated area is scaled by the upstream saturation,
  !! which requires qsat. Otherwise each cell uses its own saturation.
  !<
  subroutine actual_areas(this, conn, ar01, ar10)
    class(Xt3dFlowFormulationType), intent(in) :: this
    type(Xt3dConnectionType), intent(in) :: conn !< connection
    real(DP), intent(out) :: ar01 !< area as seen from cell 0
    real(DP), intent(out) :: ar10 !< area as seen from cell 1
    ! local
    integer(I4B) :: ihc
    real(DP) :: hwva

    if (this%inewton /= 0) then
      call this%saturated_areas(conn, ar01, ar10)
      ar01 = ar01 * this%upstream_saturation(conn)
      ar10 = ar01
    else
      ihc = this%dis%con%ihc(conn%jjs01)
      hwva = this%dis%con%hwva(conn%jjs01)
      associate (n => conn%cell0%n, m => conn%cell1%n)
        ar01 = flow_area(ihc, hwva, this%dis%top(n), this%dis%bot(n), &
                         this%sat(n), this%dis%top(m), this%dis%bot(m))
        ar10 = flow_area(ihc, hwva, this%dis%top(m), this%dis%bot(m), &
                         this%sat(m), this%dis%top(n), this%dis%bot(n))
      end associate
    end if

  end subroutine actual_areas

  !> @brief Areas for calculating the coefficients of a connection
  !!
  !! With Newton the coefficients are calculated for a unit area and scaled
  !! by scale_newton.
  !<
  subroutine coefficient_areas(this, conn, ar01, ar10)
    class(Xt3dFlowFormulationType), intent(in) :: this
    type(Xt3dConnectionType), intent(in) :: conn !< connection
    real(DP), intent(out) :: ar01 !< area as seen from cell 0
    real(DP), intent(out) :: ar10 !< area as seen from cell 1

    if (this%inewton /= 0) then
      ar01 = DONE
      ar10 = DONE
    else
      call this%actual_areas(conn, ar01, ar10)
    end if

  end subroutine coefficient_areas

  !> @brief Saturation that scales the flow area of a connection with Newton
  !!
  !! The upstream cell is the cell the saturated xt3d flow comes from. Using
  !! the flow direction rather than the head difference keeps the product of
  !! flow and saturation continuous, because the xt3d flow across a face is
  !! generally not zero when the heads of the two cells are equal. The area
  !! of a vertical connection does not depend on the saturation.
  !<
  function upstream_saturation(this, conn) result(satups)
    class(Xt3dFlowFormulationType), intent(in) :: this
    type(Xt3dConnectionType), intent(in) :: conn !< connection
    real(DP) :: satups !< saturation

    if (this%dis%con%ihc(conn%jjs01) == C3D_VERTICAL) then
      satups = DONE
    else if (this%qsat(conn%ii01) < DZERO) then
      satups = this%sat(conn%cell0%n)
    else
      satups = this%sat(conn%cell1%n)
    end if

  end function upstream_saturation

  !> @brief Add the saturated flow to qsat and scale the coefficients of a
  !! connection by the actual area (Newton only)
  !!
  !! The coefficients must be those for a unit area. The actual area depends
  !! on the upstream cell, which follows from the sign of qsat.
  !<
  subroutine scale_newton(this, conn, hnew)
    class(Xt3dFlowFormulationType) :: this
    type(Xt3dConnectionType), intent(inout) :: conn !< connection
    real(DP), dimension(:), intent(inout) :: hnew !< new head values
    ! local
    real(DP) :: ar01, ar10

    call this%saturated_areas(conn, ar01, ar10)
    this%qsat(conn%ii01) = this%qsat(conn%ii01) + &
                           this%xt3d%xt3d_flow(conn, hnew) * ar01
    ar01 = ar01 * this%upstream_saturation(conn)
    call this%xt3d%xt3d_scale_chat(conn, ar01)

  end subroutine scale_newton

  !> @brief Mark the cells whose connections need new coefficients
  !!
  !! Compares the conductivity, angles, saturation and ibound of each cell
  !! with the values at the previous call. Without Newton, the coefficients
  !! of connection n-m depend on
  !!  - the conductivity, angles, saturation and ibound of n and m,
  !!  - the ibound of the neighbors of n and m, and
  !!  - if nozee is false, the saturation of the horizontally connected
  !!    neighbors of n and m (through the connection vectors).
  !! With Newton the saved coefficients are those before scaling by area, so
  !! the saturation of n and m only matters through the connection vectors.
  !! A cell is marked in icondirty if any of these changed for its
  !! connections; connection n-m must be recomputed if n or m is marked.
  !<
  subroutine mark_changed(this)
    class(Xt3dFlowFormulationType) :: this
    ! local
    integer(I4B) :: n, ii, ichg
    real(DP), dimension(8) :: cellin

    ! icellchg is 0 if nothing changed, 1 if only the cell itself is
    ! affected, 2 if its horizontal neighbors are also affected (saturation
    ! change when nozee is false) and 3 if all neighbors are (ibound change)
    do n = 1, this%dis%nodes
      cellin(1) = this%xt3d%k11(n)
      cellin(2) = this%xt3d%k22(n)
      cellin(3) = this%xt3d%k33(n)
      cellin(4) = this%xt3d%angle1(n)
      if (this%xt3d%nozee) then
        cellin(5) = DZERO
        cellin(6) = DZERO
      else
        cellin(5) = this%xt3d%angle2(n)
        cellin(6) = this%xt3d%angle3(n)
      end if
      cellin(7) = this%sat(n)
      cellin(8) = real(this%ibound(n), DP)
      ichg = 0
      if (any(cellin(1:6) /= this%cellinsv(1:6, n))) ichg = 1
      if (cellin(7) /= this%cellinsv(7, n)) then
        if (.not. this%xt3d%nozee) then
          ichg = 2
        else if (this%inewton == 0) then
          ichg = max(ichg, 1)
        end if
      end if
      if (cellin(8) /= this%cellinsv(8, n)) ichg = 3
      if (ichg > 0) this%cellinsv(:, n) = cellin
      this%icellchg(n) = ichg
    end do

    do n = 1, this%dis%nodes
      this%icondirty(n) = min(this%icellchg(n), 1)
    end do
    do n = 1, this%dis%nodes
      if (this%icellchg(n) < 2) cycle
      do ii = this%dis%con%ia(n) + 1, this%dis%con%ia(n + 1) - 1
        if (this%icellchg(n) == 3 .or. &
            this%dis%con%ihc(this%dis%con%jas(ii)) /= 0) then
          this%icondirty(this%dis%con%ja(ii)) = 1
        end if
      end do
    end do
  end subroutine mark_changed

  !> @brief Save the coefficients of a connection for reuse and for the flow
  !! calculation
  !<
  subroutine save_chat(this, conn)
    class(Xt3dFlowFormulationType) :: this
    type(Xt3dConnectionType), intent(in) :: conn
    ! local
    integer(I4B) :: k, nnbr0, nnbr1

    nnbr0 = conn%cell0%nnbr
    nnbr1 = conn%cell1%nnbr
    k = this%ichatsv(conn%ii01)
    this%chatsv(k) = conn%chat01
    this%chatsv(k + 1:k + nnbr0) = conn%chati0(1:nnbr0)
    this%chatsv(k + nnbr0 + 1:k + nnbr0 + nnbr1) = conn%chat1j(1:nnbr1)
  end subroutine save_chat

  !> @brief Get the saved coefficients of a connection
  !<
  subroutine get_chat(this, conn)
    class(Xt3dFlowFormulationType) :: this
    type(Xt3dConnectionType), intent(inout) :: conn
    ! local
    integer(I4B) :: k, nnbr0, nnbr1

    nnbr0 = conn%cell0%nnbr
    nnbr1 = conn%cell1%nnbr
    k = this%ichatsv(conn%ii01)
    conn%chat01 = this%chatsv(k)
    conn%chati0(1:nnbr0) = this%chatsv(k + 1:k + nnbr0)
    conn%chat1j(1:nnbr1) = this%chatsv(k + nnbr0 + 1:k + nnbr0 + nnbr1)
  end subroutine get_chat

  !> @brief Find the cells with only permanently confined connections
  !!
  !! Allocates and fills iallpc, and sets lamatsaved if there are any.
  !<
  subroutine set_iallpc(this)
    use MemoryManagerModule, only: mem_reallocate
    class(Xt3dFlowFormulationType) :: this
    ! local
    integer(I4B) :: n, m, mm, ipos, jpos

    ! With the rhs option nothing is precalculated
    if (this%xt3d%ixt3d == 2) return

    call mem_reallocate(this%iallpc, this%dis%nodes, 'IALLPC', this%memoryPath)
    do n = 1, this%dis%nodes
      this%iallpc(n) = 1
    end do

    ! Go through cells and connections and set iallpc to 0 if any
    ! connected cell is not confined
    do n = 1, this%dis%nodes
      if (this%icelltype(n) /= 0) then
        this%iallpc(n) = 0
        cycle
      end if
      do ipos = this%dis%con%ia(n) + 1, this%dis%con%ia(n + 1) - 1
        m = this%dis%con%ja(ipos)
        if (m < n .or. this%ibound(m) == 0) cycle
        if (this%icelltype(m) /= 0) then
          this%iallpc(n) = 0
          this%iallpc(m) = 0
          cycle
        end if
        do jpos = this%dis%con%ia(m) + 1, this%dis%con%ia(m + 1) - 1
          mm = this%dis%con%ja(jpos)
          if (this%ibound(mm) == 0) cycle
          if (this%icelltype(mm) /= 0) then
            this%iallpc(n) = 0
            this%iallpc(m) = 0
            this%iallpc(mm) = 0
          end if
        end do
      end do
    end do

    this%lamatsaved = any(this%iallpc == 1)
    if (.not. this%lamatsaved) then
      call mem_reallocate(this%iallpc, 0, 'IALLPC', this%memoryPath)
    end if

  end subroutine set_iallpc

  !> @brief Allocate scalars and arrays
  !<
  subroutine allocate_arrays(this)
    use MemoryManagerModule, only: mem_allocate
    class(Xt3dFlowFormulationType) :: this
    ! local
    integer(I4B) :: n, m, ipos, nnbr0, nnbr1
    integer(I4B) :: nchat, nqsat

    call mem_allocate(this%lamatsaved, 'LAMATSAVED', this%memoryPath)
    call mem_allocate(this%lchatsaved, 'LCHATSAVED', this%memoryPath)
    this%lamatsaved = .false.
    this%lchatsaved = .false.

    ! saturated flow, only for Newton
    nqsat = 0
    if (this%inewton /= 0) nqsat = this%dis%nja
    call mem_allocate(this%qsat, nqsat, 'QSAT', this%memoryPath)
    this%qsat = DZERO

    ! allocated by set_iallpc if needed
    call mem_allocate(this%iallpc, 0, 'IALLPC', this%memoryPath)

    ! Saved coefficients. For each connection n-m with m > n this holds
    ! chat01 followed by chati0 for the neighbors of n and chat1j for the
    ! neighbors of m.
    call mem_allocate(this%ichatsv, this%dis%con%nja, 'ICHATSV', &
                      this%memoryPath)
    nchat = 0
    do n = 1, this%dis%nodes
      nnbr0 = this%dis%con%ia(n + 1) - this%dis%con%ia(n) - 1
      this%ichatsv(this%dis%con%ia(n)) = 0
      do ipos = this%dis%con%ia(n) + 1, this%dis%con%ia(n + 1) - 1
        m = this%dis%con%ja(ipos)
        if (m < n .or. this%iformulation(ipos) /= XT3D_FLOW) then
          this%ichatsv(ipos) = 0
          cycle
        end if
        nnbr1 = this%dis%con%ia(m + 1) - this%dis%con%ia(m) - 1
        this%ichatsv(ipos) = nchat + 1
        nchat = nchat + 1 + nnbr0 + nnbr1
      end do
    end do
    call mem_allocate(this%chatsv, nchat, 'CHATSV', this%memoryPath)
    this%chatsv = DZERO

    ! Inputs saved to find the connections whose coefficients can be reused.
    ! No input has the initial value, so all cells count as changed at first.
    call mem_allocate(this%cellinsv, 8, this%dis%nodes, 'CELLINSV', &
                      this%memoryPath)
    call mem_allocate(this%icellchg, this%dis%nodes, 'ICELLCHG', &
                      this%memoryPath)
    call mem_allocate(this%icondirty, this%dis%nodes, 'ICONDIRTY', &
                      this%memoryPath)
    this%cellinsv = -huge(DONE)
    this%icellchg = 1
    this%icondirty = 1

  end subroutine allocate_arrays

  !> @brief Deallocate variables
  !<
  subroutine xt3d_flow_da(this)
    use MemoryManagerModule, only: mem_deallocate
    class(Xt3dFlowFormulationType) :: this

    call mem_deallocate(this%lamatsaved)
    call mem_deallocate(this%lchatsaved)
    call mem_deallocate(this%qsat)
    call mem_deallocate(this%iallpc)
    call mem_deallocate(this%ichatsv)
    call mem_deallocate(this%chatsv)
    call mem_deallocate(this%cellinsv)
    call mem_deallocate(this%icellchg)
    call mem_deallocate(this%icondirty)

  end subroutine xt3d_flow_da

end module GwfNpfXt3dModule
