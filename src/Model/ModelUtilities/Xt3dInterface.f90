!> @brief XT3D gradient-based flux across cell faces
!!
!! Calculates the coefficients that express the flux across a face in the
!! values at the two cells and their neighbors, for a given conductivity
!! tensor and given face areas, and adds them to the matrix. How the areas
!! follow from the state of the cells is left to the caller:
!! GwfNpfXt3dModule for flow, and the DSP and CND packages for transport.
!<
module Xt3dModule

  use KindModule, only: DP, I4B
  use ConstantsModule, only: DZERO, LENMEMPATH
  use BaseDisModule, only: DisBaseType
  use MemoryHelperModule, only: create_mem_path
  use MatrixBaseModule
  implicit none

  public Xt3dType
  public :: xt3d_cr

  !> @brief A cell with the geometry and conductivity needed by xt3d
  !<
  type, public :: Xt3dCellType
    integer(I4B) :: n = 0 !< cell number
    integer(I4B) :: nnbr = 0 !< number of neighbors
    integer(I4B), dimension(:), allocatable :: inbr !< neighbor cell numbers (0 if inactive)
    logical :: lloaded = .false. !< true if the variables below are set for this cell
    logical :: allhc = .true. !< true if all active connections are horizontal
    real(DP), dimension(:, :), allocatable :: vc !< connection unit-vectors
    real(DP), dimension(:, :), allocatable :: vn !< interface unit normals
    real(DP), dimension(:), allocatable :: dl !< connection lengths within the cell
    real(DP), dimension(:), allocatable :: dln !< connection lengths within the neighbors
    real(DP), dimension(3, 3) :: ck = DZERO !< conductivity tensor
  end type Xt3dCellType

  !> @brief The connection between cells 0 and 1 with its xt3d coefficients
  !!
  !! The flow into cell 0 from cell 1 is
  !!    chat01 * (h1 - h0) + sum(chati0 * (hi - h0)) - sum(chat1j * (hj - h1))
  !! with i the neighbors of cell 0 and j the neighbors of cell 1.
  !<
  type, public :: Xt3dConnectionType
    type(Xt3dCellType) :: cell0 !< cell 0
    type(Xt3dCellType) :: cell1 !< cell 1
    integer(I4B) :: il01 = 0 !< local number of cell 1 in the neighbors of cell 0
    integer(I4B) :: il10 = 0 !< local number of cell 0 in the neighbors of cell 1
    integer(I4B) :: ii00 = 0 !< position of the diagonal of cell 0 in ja
    integer(I4B) :: ii01 = 0 !< position of connection 0-1 in ja
    integer(I4B) :: ii11 = 0 !< position of the diagonal of cell 1 in ja
    integer(I4B) :: ii10 = 0 !< position of connection 1-0 in ja
    integer(I4B) :: jjs01 = 0 !< position of the connection in the symmetric arrays
    real(DP) :: chat01 = DZERO !< coefficient for connection 0-1
    real(DP), dimension(:), allocatable :: chati0 !< coefficients for the neighbors of cell 0
    real(DP), dimension(:), allocatable :: chat1j !< coefficients for the neighbors of cell 1
  end type Xt3dConnectionType

  type Xt3dType

    character(len=LENMEMPATH) :: memoryPath !< location in memory manager for storing package variables
    integer(I4B), pointer :: inunit => null() !< unit number from where xt3d was read
    integer(I4B), pointer :: iout => null() !< unit number for output
    integer(I4B), dimension(:), pointer, contiguous :: ibound => null() !< pointer to model ibound
    integer(I4B), dimension(:), pointer, contiguous :: iax => null() !< ia array for extended neighbors used by xt3d
    integer(I4B), dimension(:), pointer, contiguous :: jax => null() !< ja array for extended neighbors used by xt3d
    integer(I4B), dimension(:), pointer, contiguous :: idxglox => null() !< mapping array for extended neighbors used by xt3d
    integer(I4B), dimension(:), pointer, contiguous :: ia_xt3d => null() !< ia array for local extended xt3d connections (no diagonal)
    integer(I4B), dimension(:), pointer, contiguous :: ja_xt3d => null() !< ja array for local extended xt3d connections (no diagonal)
    integer(I4B), pointer :: numextnbrs => null() !< dimension of jax array
    integer(I4B), pointer :: ixt3d => null() !< xt3d flag (0 is off, 1 is lhs, 2 is rhs)
    logical, pointer :: nozee => null() !< nozee flag
    real(DP), dimension(:, :), pointer, contiguous :: rmatck => null() !< rotation matrix for the conductivity tensor
    integer(I4B), pointer :: nbrmax => null() !< maximum number of neighbors for any cell
    real(DP), dimension(:), pointer, contiguous :: amatpc => null() !< precalculated contributions to amat, direct neighbors
    real(DP), dimension(:), pointer, contiguous :: amatpcx => null() !< precalculated contributions to amat, extended neighbors
    class(DisBaseType), pointer :: dis => null() !< discretization object
    ! pointers to npf variables
    real(DP), dimension(:), pointer, contiguous :: k11 => null() !< horizontal hydraulic conductivity
    real(DP), dimension(:), pointer, contiguous :: k22 => null() !< minor axis of horizontal hydraulic conductivity ellipse
    real(DP), dimension(:), pointer, contiguous :: k33 => null() !< vertical hydraulic conductivity
    integer(I4B), pointer :: ik22 => null() !< flag indicates K22 was read
    integer(I4B), pointer :: ik33 => null() !< flag indicates K33 was read
    real(DP), dimension(:), pointer, contiguous :: sat => null() !< saturation (0. to 1.) for each cell
    integer(I4B), pointer :: iangle1 => null() !< flag to indicate angle1 was read
    integer(I4B), pointer :: iangle2 => null() !< flag to indicate angle2 was read
    integer(I4B), pointer :: iangle3 => null() !< flag to indicate angle3 was read
    real(DP), dimension(:), pointer, contiguous :: angle1 => null() !< k ellipse rotation in xy plane around z axis (yaw)
    real(DP), dimension(:), pointer, contiguous :: angle2 => null() !< k ellipse rotation up from xy plane around y axis (pitch)
    real(DP), dimension(:), pointer, contiguous :: angle3 => null() !< k tensor rotation around x axis (roll)

  contains

    procedure :: xt3d_df
    procedure :: xt3d_ac
    procedure :: xt3d_mc
    procedure :: xt3d_ar
    procedure :: xt3d_da
    ! coefficients of a single connection
    procedure :: xt3d_init_conn
    procedure :: xt3d_set_cell
    procedure :: xt3d_set_conn
    procedure :: xt3d_set_conn_nm
    procedure :: xt3d_calc_chat
    procedure :: xt3d_scale_chat
    procedure :: xt3d_flow
    procedure :: xt3d_assemble
    ! precalculated matrix terms
    procedure :: xt3d_init_pc
    procedure :: xt3d_assemble_pc
    procedure :: xt3d_fc_pc
    ! all connections, for given face areas
    procedure :: xt3d_calc_pc
    procedure :: xt3d_flowja
    ! private
    procedure, private :: allocate_scalars
    procedure, private :: allocate_arrays
    procedure, private :: xt3d_load
    procedure, private :: xt3d_load_inbr
    procedure, private :: xt3d_indices
    procedure, private :: xt3d_amat_nbrs
    procedure, private :: xt3d_amatpc_nbrs
    procedure, private :: xt3d_amat_nbrnbrs
    procedure, private :: xt3d_amatpcx_nbrnbrs
    procedure, private :: xt3d_get_iinm
    procedure, private :: xt3d_get_iinmx
    procedure, private :: xt3d_rhs
    procedure, private :: xt3d_fillrmatck
    procedure, private :: xt3d_qnbrs

  end type Xt3dType

contains

  !> @brief Create a new xt3d object
  !<
  subroutine xt3d_cr(xt3dobj, name_model, inunit, iout)
    ! -- dummy
    type(Xt3dType), pointer :: xt3dobj
    character(len=*), intent(in) :: name_model
    integer(I4B), intent(in) :: inunit
    integer(I4B), intent(in) :: iout
    !
    ! -- Create the object
    allocate (xt3dobj)
    !
    ! -- Assign the memory path
    xt3dobj%memoryPath = create_mem_path(name_model, 'XT3D')
    !
    ! -- Allocate scalars
    call xt3dobj%allocate_scalars()
    !
    ! -- Set variables
    xt3dobj%inunit = inunit
    xt3dobj%iout = iout
  end subroutine xt3d_cr

  !> @brief Define the xt3d object
  !<
  subroutine xt3d_df(this, dis)
    ! -- dummy
    class(Xt3dType) :: this
    class(DisBaseType), pointer, intent(inout) :: dis
    !
    this%dis => dis
  end subroutine xt3d_df

  !> @brief Add connections for extended neighbors to the sparse matrix
  !!
  !! Extended neighbors are only added for the connections that use xt3d.
  !<
  subroutine xt3d_ac(this, moffset, sparse, lxt3d)
    ! -- modules
    use SparseModule, only: sparsematrix
    use MemoryManagerModule, only: mem_allocate
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B), intent(in) :: moffset
    type(sparsematrix), intent(inout) :: sparse
    logical, dimension(:), intent(in), optional :: lxt3d !< (size:nja) true for connections that use xt3d; default is all
    ! -- local
    type(sparsematrix) :: sparse_xt3d
    integer(I4B) :: i, j, k, jj, kk, iglo, kglo, iadded
    integer(I4B) :: nnz
    integer(I4B) :: ierror
    !
    ! -- If not rhs, add connections
    if (this%ixt3d == 1) then
      ! -- Assume nnz is 19, which is an approximate value
      !    based on a 3d structured grid
      nnz = 19
      call sparse_xt3d%init(this%dis%nodes, this%dis%nodes, nnz)
      !
      ! -- Loop over nodes and store extended xt3d neighbors
      !    temporarily in sparse_xt3d; this will be converted to
      !    ia_xt3d and ja_xt3d next
      do i = 1, this%dis%nodes
        iglo = i + moffset
        ! -- loop over neighbors
        do jj = this%dis%con%ia(i) + 1, this%dis%con%ia(i + 1) - 1
          if (present(lxt3d)) then
            if (.not. lxt3d(jj)) cycle
          end if
          j = this%dis%con%ja(jj)
          ! -- loop over neighbors of neighbors
          do kk = this%dis%con%ia(j) + 1, this%dis%con%ia(j + 1) - 1
            k = this%dis%con%ja(kk)
            kglo = k + moffset
            call sparse_xt3d%addconnection(i, k, 1)
          end do
        end do
      end do
      !
      ! -- calculate ia_xt3d and ja_xt3d from sparse_xt3d and
      !    then destroy sparse
      call mem_allocate(this%ia_xt3d, this%dis%nodes + 1, 'IA_XT3D', &
                        trim(this%memoryPath))
      call mem_allocate(this%ja_xt3d, sparse_xt3d%nnz, 'JA_XT3D', &
                        trim(this%memoryPath))
      call sparse_xt3d%filliaja(this%ia_xt3d, this%ja_xt3d, ierror)
      call sparse_xt3d%destroy()
      !
      ! -- add extended neighbors to sparse and count number of
      !    extended neighbors
      do i = 1, this%dis%nodes
        iglo = i + moffset
        do kk = this%ia_xt3d(i), this%ia_xt3d(i + 1) - 1
          k = this%ja_xt3d(kk)
          kglo = k + moffset
          call sparse%addconnection(iglo, kglo, 1, iadded)
          this%numextnbrs = this%numextnbrs + 1
        end do
      end do
    else
      ! -- Arrays not needed; set to size zero
      call mem_allocate(this%ia_xt3d, 0, 'IA_XT3D', trim(this%memoryPath))
      call mem_allocate(this%ja_xt3d, 0, 'JA_XT3D', trim(this%memoryPath))
    end if
  end subroutine xt3d_ac

  !> @brief Map connections and construct iax, jax, and idxglox
  !<
  subroutine xt3d_mc(this, moffset, matrix_sln)
    ! -- modules
    use MemoryManagerModule, only: mem_allocate
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B), intent(in) :: moffset
    class(MatrixBaseType), pointer :: matrix_sln
    ! -- local
    integer(I4B) :: i, j, iglo, jglo, niax, njax, ipos
    integer(I4B) :: ipos_sln, icol_first, icol_last
    integer(I4B) :: jj_xt3d
    integer(I4B) :: igfirstnod, iglastnod
    logical :: isextnbr
    !
    ! -- If not rhs, map connections for extended neighbors and construct iax,
    ! -- jax, and idxglox
    if (this%ixt3d == 1) then
      !
      ! -- calculate the first node for the model and the last node in global
      !    numbers
      igfirstnod = moffset + 1
      iglastnod = moffset + this%dis%nodes
      !
      ! -- allocate iax, jax, and idxglox
      niax = this%dis%nodes + 1
      njax = this%numextnbrs ! + 1
      call mem_allocate(this%iax, niax, 'IAX', trim(this%memoryPath))
      call mem_allocate(this%jax, njax, 'JAX', trim(this%memoryPath))
      call mem_allocate(this%idxglox, njax, 'IDXGLOX', trim(this%memoryPath))
      !
      ! -- load first iax entry
      ipos = 1
      this%iax(1) = ipos
      !
      ! -- loop over nodes
      do i = 1, this%dis%nodes
        !
        ! -- calculate global node number
        iglo = i + moffset
        icol_first = matrix_sln%get_first_col_pos(iglo)
        icol_last = matrix_sln%get_last_col_pos(iglo)
        do ipos_sln = icol_first, icol_last
          !
          ! -- if jglo is in a different model, then it cannot be an extended
          !    neighbor, so skip over it
          jglo = matrix_sln%get_column(ipos_sln)
          if (jglo < igfirstnod .or. jglo > iglastnod) then
            cycle
          end if
          !
          ! -- Check to see if this local connection was added by
          !    xt3d.  If not, then this connection was added by
          !    something else, such as an interface model.
          j = jglo - moffset
          isextnbr = .false.
          do jj_xt3d = this%ia_xt3d(i), this%ia_xt3d(i + 1) - 1
            if (j == this%ja_xt3d(jj_xt3d)) then
              isextnbr = .true.
              exit
            end if
          end do
          !
          ! -- if an extended neighbor, add it to jax and idxglox
          if (isextnbr) then
            this%jax(ipos) = matrix_sln%get_column(ipos_sln) - moffset
            this%idxglox(ipos) = ipos_sln
            ipos = ipos + 1
          end if
        end do
        ! -- load next iax entry
        this%iax(i + 1) = ipos
      end do
      !
    else
      !
      call mem_allocate(this%iax, 0, 'IAX', trim(this%memoryPath))
      call mem_allocate(this%jax, 0, 'JAX', trim(this%memoryPath))
      call mem_allocate(this%idxglox, 0, 'IDXGLOX', trim(this%memoryPath))
      !
    end if
  end subroutine xt3d_mc

  !> @brief Allocate and Read
  !<
  subroutine xt3d_ar(this, ibound, k11, ik33, k33, sat, ik22, k22, iangle1, &
                     iangle2, iangle3, angle1, angle2, angle3)
    ! -- modules
    use SimModule, only: store_error
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B), dimension(:), pointer, contiguous, intent(inout) :: ibound
    real(DP), dimension(:), intent(in), pointer, contiguous :: k11
    integer(I4B), intent(in), pointer :: ik33
    real(DP), dimension(:), intent(in), pointer, contiguous :: k33
    real(DP), dimension(:), intent(in), pointer, contiguous :: sat
    integer(I4B), intent(in), pointer :: ik22
    real(DP), dimension(:), intent(in), pointer, contiguous :: k22
    integer(I4B), intent(in), pointer :: iangle1
    integer(I4B), intent(in), pointer :: iangle2
    integer(I4B), intent(in), pointer :: iangle3
    real(DP), dimension(:), intent(in), pointer, contiguous :: angle1
    real(DP), dimension(:), intent(in), pointer, contiguous :: angle2
    real(DP), dimension(:), intent(in), pointer, contiguous :: angle3
    ! -- local
    integer(I4B) :: n, nnbrs
    ! -- formats
    character(len=*), parameter :: fmtheader = &
                                   "(1x, /1x, 'XT3D is active.'//)"
    !
    ! -- Print a message identifying the xt3d module.
    if (this%iout > 0) then
      write (this%iout, fmtheader)
    end if
    !
    ! -- Store pointers to arguments that were passed in
    this%ibound => ibound
    this%k11 => k11
    this%ik33 => ik33
    this%k33 => k33
    this%sat => sat
    this%ik22 => ik22
    this%k22 => k22
    this%iangle1 => iangle1
    this%iangle2 => iangle2
    this%iangle3 => iangle3
    this%angle1 => angle1
    this%angle2 => angle2
    this%angle3 => angle3
    !
    ! -- If angle1 and angle2 were not specified, then there is no z
    !    component in the xt3d formulation for horizontal connections.
    if (this%iangle2 == 0) this%nozee = .true.
    !
    ! -- Determine the maximum number of neighbors for any cell.
    this%nbrmax = 0
    do n = 1, this%dis%nodes
      nnbrs = this%dis%con%ia(n + 1) - this%dis%con%ia(n) - 1
      this%nbrmax = max(nnbrs, this%nbrmax)
    end do
    !
    ! -- Check to make sure dis package can calculate connection direction info
    if (this%dis%icondir == 0) then
      call store_error('Vertices not specified for discretization package, '// &
                       'but XT3D is active: '//trim(adjustl(this%memoryPath))// &
                       '. Vertices must be specified in discretization '// &
                       'package in order to use XT3D.', terminate=.TRUE.)
    end if
    !
    ! -- Check to make sure ANGLEDEGX is available for interface normals
    if (this%dis%con%ianglex == 0) then
      call store_error('ANGLDEGX is not specified in the DIS package, '// &
                       'but XT3D is active: '//trim(adjustl(this%memoryPath))// &
                       '. ANGLDEGX must be provided in discretization '// &
                       'package in order to use XT3D.', terminate=.TRUE.)
    end if
    !
    ! -- allocate arrays
    call this%allocate_arrays()
  end subroutine xt3d_ar

  !> @brief Set the precalculated matrix terms to zero
  !!
  !! Must be called before xt3d_assemble_pc.
  !<
  subroutine xt3d_init_pc(this)
    ! -- modules
    use MemoryManagerModule, only: mem_reallocate
    ! -- dummy
    class(Xt3dType) :: this
    ! -- local
    integer(I4B) :: n
    !
    if (size(this%amatpc) == 0) then
      call mem_reallocate(this%amatpc, this%dis%nja, 'AMATPC', this%memoryPath)
      call mem_reallocate(this%amatpcx, this%numextnbrs, 'AMATPCX', &
                          this%memoryPath)
    end if
    do n = 1, size(this%amatpc)
      this%amatpc(n) = DZERO
    end do
    do n = 1, size(this%amatpcx)
      this%amatpcx(n) = DZERO
    end do
  end subroutine xt3d_init_pc

  !> @brief Add the coefficients of a connection to the precalculated matrix
  !! terms
  !<
  subroutine xt3d_assemble_pc(this, conn)
    ! -- dummy
    class(Xt3dType) :: this
    type(Xt3dConnectionType), intent(inout) :: conn
    ! -- local
    integer(I4B) :: nodes
    !
    nodes = this%dis%nodes
    associate (n => conn%cell0%n, m => conn%cell1%n, &
               ii00 => conn%ii00, ii01 => conn%ii01, &
               ii11 => conn%ii11, ii10 => conn%ii10, &
               nnbr0 => conn%cell0%nnbr, inbr0 => conn%cell0%inbr, &
               nnbr1 => conn%cell1%nnbr, inbr1 => conn%cell1%inbr)
      this%amatpc(ii00) = this%amatpc(ii00) - conn%chat01
      this%amatpc(ii01) = this%amatpc(ii01) + conn%chat01
      this%amatpc(ii11) = this%amatpc(ii11) - conn%chat01
      this%amatpc(ii10) = this%amatpc(ii10) + conn%chat01
      call this%xt3d_amatpc_nbrs(nodes, n, ii00, nnbr0, inbr0, conn%chati0)
      call this%xt3d_amatpcx_nbrnbrs(nodes, n, m, ii01, nnbr1, inbr1, &
                                     conn%chat1j)
      call this%xt3d_amatpc_nbrs(nodes, m, ii11, nnbr1, inbr1, conn%chat1j)
      call this%xt3d_amatpcx_nbrnbrs(nodes, m, n, ii10, nnbr0, inbr0, &
                                     conn%chati0)
    end associate
  end subroutine xt3d_assemble_pc

  !> @brief Add the precalculated matrix terms to the matrix
  !<
  subroutine xt3d_fc_pc(this, matrix_sln, idxglo)
    ! -- dummy
    class(Xt3dType) :: this
    class(MatrixBaseType), pointer :: matrix_sln
    integer(I4B), intent(in), dimension(:) :: idxglo
    ! -- local
    integer(I4B) :: i
    !
    do i = 1, this%dis%con%nja
      call matrix_sln%add_value_pos(idxglo(i), this%amatpc(i))
    end do
    do i = 1, this%numextnbrs
      call matrix_sln%add_value_pos(this%idxglox(i), this%amatpcx(i))
    end do
  end subroutine xt3d_fc_pc

  !> @brief Precalculate the matrix terms of all connections
  !<
  subroutine xt3d_calc_pc(this, area)
    ! -- dummy
    class(Xt3dType) :: this
    real(DP), intent(in), dimension(:) :: area !< (size:nja) area of the face between n and m as seen from n
    ! -- local
    type(Xt3dConnectionType) :: conn
    integer(I4B) :: n, m, il0
    !
    call this%xt3d_init_pc()
    call this%xt3d_init_conn(conn)
    do n = 1, this%dis%nodes
      if (this%ibound(n) == 0) cycle
      call this%xt3d_set_cell(conn%cell0, n)
      ! -- Loop over active neighbors of cell 0 that have a higher
      ! -- cell number (taking advantage of reciprocity).
      do il0 = 1, conn%cell0%nnbr
        if (this%dis%con%mask(this%dis%con%ia(n) + il0) == 0) cycle
        m = conn%cell0%inbr(il0)
        ! -- Skip if neighbor is inactive or has lower cell number.
        if ((m .eq. 0) .or. (m .lt. n)) cycle
        call this%xt3d_set_conn(conn, il0)
        call this%xt3d_calc_chat(conn, area(conn%ii01), area(conn%ii10))
        call this%xt3d_assemble_pc(conn)
      end do
    end do
  end subroutine xt3d_calc_pc

  !> @brief Calculate the flow of all connections and add it to flowja
  !<
  subroutine xt3d_flowja(this, hnew, flowja, area)
    ! -- dummy
    class(Xt3dType) :: this
    real(DP), intent(inout), dimension(:) :: hnew
    real(DP), intent(inout), dimension(:) :: flowja
    real(DP), intent(in), dimension(:) :: area !< (size:nja) area of the face between n and m as seen from n
    ! -- local
    type(Xt3dConnectionType) :: conn
    integer(I4B) :: n, m, il0
    real(DP) :: qnm
    !
    call this%xt3d_init_conn(conn)
    do n = 1, this%dis%nodes
      if (this%ibound(n) .eq. 0) cycle
      call this%xt3d_set_cell(conn%cell0, n)
      ! -- Loop over active neighbors of cell 0 that have a higher
      !    cell number (taking advantage of reciprocity).
      do il0 = 1, conn%cell0%nnbr
        m = conn%cell0%inbr(il0)
        ! -- Skip if neighbor is inactive or has lower cell number.
        if ((m .eq. 0) .or. (m .lt. n)) cycle
        call this%xt3d_set_conn(conn, il0)
        call this%xt3d_calc_chat(conn, area(conn%ii01), area(conn%ii10))
        qnm = this%xt3d_flow(conn, hnew)
        flowja(conn%ii01) = flowja(conn%ii01) + qnm
        flowja(conn%ii10) = flowja(conn%ii10) - qnm
      end do
    end do
  end subroutine xt3d_flowja

  !> @brief Deallocate variables
  !<
  subroutine xt3d_da(this)
    ! -- modules
    use MemoryManagerModule, only: mem_deallocate
    ! -- dummy
    class(Xt3dType) :: this
    !
    ! -- Deallocate arrays
    if (this%ixt3d /= 0) then
      call mem_deallocate(this%iax)
      call mem_deallocate(this%jax)
      call mem_deallocate(this%idxglox)
      call mem_deallocate(this%ia_xt3d)
      call mem_deallocate(this%ja_xt3d)
      call mem_deallocate(this%rmatck)
      call mem_deallocate(this%amatpc)
      call mem_deallocate(this%amatpcx)
    end if
    !
    ! -- Scalars
    call mem_deallocate(this%ixt3d)
    call mem_deallocate(this%inunit)
    call mem_deallocate(this%iout)
    call mem_deallocate(this%numextnbrs)
    call mem_deallocate(this%nozee)
    call mem_deallocate(this%nbrmax)
  end subroutine xt3d_da

  !> @brief Allocate scalar pointer variables
  !<
  subroutine allocate_scalars(this)
    ! -- modules
    use MemoryManagerModule, only: mem_allocate
    ! -- dummy
    class(Xt3dType) :: this
    !
    ! -- Allocate scalars
    call mem_allocate(this%ixt3d, 'IXT3D', this%memoryPath)
    call mem_allocate(this%nbrmax, 'NBRMAX', this%memoryPath)
    call mem_allocate(this%inunit, 'INUNIT', this%memoryPath)
    call mem_allocate(this%iout, 'IOUT', this%memoryPath)
    call mem_allocate(this%numextnbrs, 'NUMEXTNBRS', this%memoryPath)
    call mem_allocate(this%nozee, 'NOZEE', this%memoryPath)
    !
    ! -- Initialize value
    this%ixt3d = 0
    this%nbrmax = 0
    this%inunit = 0
    this%iout = 0
    this%numextnbrs = 0
    this%nozee = .false.
  end subroutine allocate_scalars

  !> @brief Allocate xt3d arrays
  !<
  subroutine allocate_arrays(this)
    ! -- modules
    use MemoryManagerModule, only: mem_allocate
    ! -- dummy
    class(Xt3dType) :: this
    !
    ! -- Precalculated matrix terms are allocated by xt3d_init_pc when used
    call mem_allocate(this%amatpc, 0, 'AMATPC', this%memoryPath)
    call mem_allocate(this%amatpcx, 0, 'AMATPCX', this%memoryPath)
    !
    ! -- Allocate work arrays
    call mem_allocate(this%rmatck, 3, 3, 'RMATCK', this%memoryPath)
    this%rmatck = DZERO
  end subroutine allocate_arrays

  !> @brief Set various indices for XT3D.
  !<
  subroutine xt3d_indices(this, n, m, il0, ii01, jjs01, il01, il10, &
                          ii00, ii11, ii10)
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B) :: n, m, il0, ii01, jjs01, il01, il10, ii00, ii11, ii10
    ! -- local
    integer(I4B) :: iinm
    !
    ! -- Set local number of node 0-1 connection (local cell number of cell 1
    !    in cell 0's neighbor list).
    il01 = il0
    ! -- Set local number of node 1-0 connection (local cell number of cell 0
    !    in cell 1's neighbor list).
    call this%xt3d_get_iinm(m, n, iinm)
    il10 = iinm - this%dis%con%ia(m)
    ! -- Set index of node 0 diagonal in the ja array.
    ii00 = this%dis%con%ia(n)
    ! -- Set index of node 0-1 connection in the ja array.
    ii01 = ii00 + il01
    ! -- Set symmetric index of node 0-1 connection.
    jjs01 = this%dis%con%jas(ii01)
    ! -- Set index of node 1 diagonal in the ja array.
    ii11 = this%dis%con%ia(m)
    ! -- Set index of node 1-0 connection in the ja array.
    ii10 = ii11 + il10
  end subroutine xt3d_indices

  !> @brief Allocate the work arrays of a connection
  !<
  subroutine xt3d_init_conn(this, conn)
    ! -- dummy
    class(Xt3dType) :: this
    type(Xt3dConnectionType), intent(inout) :: conn
    !
    call init_cell(conn%cell0)
    call init_cell(conn%cell1)
    allocate (conn%chati0(this%nbrmax))
    allocate (conn%chat1j(this%nbrmax))
  contains
    subroutine init_cell(cell)
      type(Xt3dCellType), intent(inout) :: cell
      allocate (cell%inbr(this%nbrmax))
      allocate (cell%vc(this%nbrmax, 3))
      allocate (cell%vn(this%nbrmax, 3))
      allocate (cell%dl(this%nbrmax))
      allocate (cell%dln(this%nbrmax))
    end subroutine init_cell
  end subroutine xt3d_init_conn

  !> @brief Set the cell number and neighbor list
  !!
  !! The geometry and conductivity are not loaded until xt3d_calc_chat needs
  !! them.
  !<
  subroutine xt3d_set_cell(this, cell, n)
    ! -- dummy
    class(Xt3dType) :: this
    type(Xt3dCellType), intent(inout) :: cell
    integer(I4B), intent(in) :: n !< cell number
    !
    cell%n = n
    cell%nnbr = this%dis%con%ia(n + 1) - this%dis%con%ia(n) - 1
    call this%xt3d_load_inbr(cell%n, cell%nnbr, cell%inbr)
    cell%lloaded = .false.
  end subroutine xt3d_set_cell

  !> @brief Set the connection of cell 0 with one of its active neighbors
  !!
  !! Cell 0 must have been set with xt3d_set_cell.
  !<
  subroutine xt3d_set_conn(this, conn, il0)
    ! -- dummy
    class(Xt3dType) :: this
    type(Xt3dConnectionType), intent(inout) :: conn
    integer(I4B), intent(in) :: il0 !< local number of cell 1 in the neighbors of cell 0
    !
    call this%xt3d_set_cell(conn%cell1, conn%cell0%inbr(il0))
    call this%xt3d_indices(conn%cell0%n, conn%cell1%n, il0, conn%ii01, &
                           conn%jjs01, conn%il01, conn%il10, conn%ii00, &
                           conn%ii11, conn%ii10)
  end subroutine xt3d_set_conn

  !> @brief Set the connection between cells n and m
  !<
  subroutine xt3d_set_conn_nm(this, conn, n, m)
    ! -- dummy
    class(Xt3dType) :: this
    type(Xt3dConnectionType), intent(inout) :: conn
    integer(I4B), intent(in) :: n !< cell 0
    integer(I4B), intent(in) :: m !< cell 1, an active neighbor of n
    ! -- local
    integer(I4B) :: ipos
    !
    call this%xt3d_set_cell(conn%cell0, n)
    call this%xt3d_get_iinm(n, m, ipos)
    call this%xt3d_set_conn(conn, ipos - this%dis%con%ia(n))
  end subroutine xt3d_set_conn_nm

  !> @brief Load the conductivity and connection info for a cell
  !<
  subroutine xt3d_load(this, cell)
    ! -- dummy
    class(Xt3dType) :: this
    type(Xt3dCellType), intent(inout) :: cell
    ! -- local
    integer(I4B) :: n, il, ii, jj, jjs
    integer(I4B) :: ihcnjj
    real(DP) :: cl1njj, cl2njj, dltot, ooclsum
    !
    ! -- Set conductivity tensor for cell.
    n = cell%n
    cell%ck = DZERO
    cell%ck(1, 1) = this%k11(n)
    cell%ck(2, 2) = this%k22(n)
    cell%ck(3, 3) = this%k33(n)
    call this%xt3d_fillrmatck(n)
    cell%ck = matmul(this%rmatck, cell%ck)
    cell%ck = matmul(cell%ck, transpose(this%rmatck))
    !
    ! -- Load the connections with active neighbors. Compute direct connection
    !    lengths from perpendicular connection lengths. Also determine if all
    !    active connections are horizontal.
    cell%allhc = .true.
    do il = 1, cell%nnbr
      if (cell%inbr(il) == 0) cycle
      ii = il + this%dis%con%ia(n)
      jj = cell%inbr(il)
      jjs = this%dis%con%jas(ii)
      !
      ! -- DISV and DIS
      ihcnjj = this%dis%con%ihc(jjs)
      call this%dis%connection_normal(n, jj, ihcnjj, cell%vn(il, 1), &
                                      cell%vn(il, 2), cell%vn(il, 3), ii)
      call this%dis%connection_vector(n, jj, this%nozee, this%sat(n), &
                                      this%sat(jj), ihcnjj, cell%vc(il, 1), &
                                      cell%vc(il, 2), cell%vc(il, 3), dltot)
      if (jj > n) then
        cl1njj = this%dis%con%cl1(jjs)
        cl2njj = this%dis%con%cl2(jjs)
      else
        cl1njj = this%dis%con%cl2(jjs)
        cl2njj = this%dis%con%cl1(jjs)
      end if
      ooclsum = 1d0 / (cl1njj + cl2njj)
      cell%dl(il) = dltot * cl1njj * ooclsum
      cell%dln(il) = dltot * cl2njj * ooclsum
      if (ihcnjj .eq. 0) cell%allhc = .false.
    end do
    cell%lloaded = .true.
  end subroutine xt3d_load

  !> @brief Calculate the coefficients of a connection for the given areas
  !<
  subroutine xt3d_calc_chat(this, conn, ar01, ar10)
    ! -- modules
    use Xt3dAlgorithmModule, only: qconds
    ! -- dummy
    class(Xt3dType) :: this
    type(Xt3dConnectionType), intent(inout) :: conn
    real(DP), intent(in) :: ar01 !< interface area as seen from cell 0
    real(DP), intent(in) :: ar10 !< interface area as seen from cell 1
    ! -- local
    real(DP) :: a01, a10
    !
    if (.not. conn%cell0%lloaded) call this%xt3d_load(conn%cell0)
    if (.not. conn%cell1%lloaded) call this%xt3d_load(conn%cell1)
    a01 = ar01
    a10 = ar10
    associate (c0 => conn%cell0, c1 => conn%cell1)
      call qconds(this%nbrmax, c0%nnbr, c0%inbr, conn%il01, c0%vc, c0%vn, &
                  c0%dl, c0%dln, c0%ck, c1%nnbr, c1%inbr, conn%il10, c1%vc, &
                  c1%vn, c1%dl, c1%dln, c1%ck, a01, a10, c0%allhc, c1%allhc, &
                  conn%chat01, conn%chati0, conn%chat1j)
    end associate
  end subroutine xt3d_calc_chat

  !> @brief Multiply the coefficients of a connection by a factor
  !<
  subroutine xt3d_scale_chat(this, conn, factor)
    ! -- dummy
    class(Xt3dType) :: this
    type(Xt3dConnectionType), intent(inout) :: conn
    real(DP), intent(in) :: factor
    ! -- local
    integer(I4B) :: nnbr0, nnbr1
    !
    ! -- Entries beyond the number of neighbors are not always set
    nnbr0 = conn%cell0%nnbr
    nnbr1 = conn%cell1%nnbr
    conn%chat01 = conn%chat01 * factor
    conn%chati0(1:nnbr0) = conn%chati0(1:nnbr0) * factor
    conn%chat1j(1:nnbr1) = conn%chat1j(1:nnbr1) * factor
  end subroutine xt3d_scale_chat

  !> @brief Calculate the flow into cell 0 from cell 1
  !<
  function xt3d_flow(this, conn, hnew) result(qnm)
    ! -- dummy
    class(Xt3dType) :: this
    type(Xt3dConnectionType), intent(inout) :: conn
    real(DP), intent(inout), dimension(:) :: hnew
    ! -- return
    real(DP) :: qnm
    ! -- local
    integer(I4B) :: n, m
    real(DP) :: qnbrs
    !
    n = conn%cell0%n
    m = conn%cell1%n
    ! -- Contribution to flow from primary connection.
    qnm = conn%chat01 * (hnew(m) - hnew(n))
    ! -- Contribution from immediate neighbors of cell 0.
    call this%xt3d_qnbrs(this%dis%nodes, n, m, conn%cell0%nnbr, &
                         conn%cell0%inbr, conn%chati0, hnew, qnbrs)
    qnm = qnm + qnbrs
    ! -- Contribution from immediate neighbors of cell 1.
    call this%xt3d_qnbrs(this%dis%nodes, m, n, conn%cell1%nnbr, &
                         conn%cell1%inbr, conn%chat1j, hnew, qnbrs)
    qnm = qnm - qnbrs
  end function xt3d_flow

  !> @brief Add the coefficients of a connection to the rows of cells 0 and 1
  !<
  subroutine xt3d_assemble(this, conn, matrix_sln, idxglo, rhs, hnew)
    ! -- dummy
    class(Xt3dType) :: this
    type(Xt3dConnectionType), intent(inout) :: conn
    class(MatrixBaseType), pointer :: matrix_sln
    integer(I4B), intent(in), dimension(:) :: idxglo
    real(DP), intent(inout), dimension(:) :: rhs
    real(DP), intent(inout), dimension(:) :: hnew
    ! -- local
    integer(I4B) :: nodes, nja
    !
    nodes = this%dis%nodes
    nja = this%dis%con%nja
    associate (n => conn%cell0%n, m => conn%cell1%n, &
               ii00 => conn%ii00, ii01 => conn%ii01, &
               ii11 => conn%ii11, ii10 => conn%ii10, &
               nnbr0 => conn%cell0%nnbr, inbr0 => conn%cell0%inbr, &
               nnbr1 => conn%cell1%nnbr, inbr1 => conn%cell1%inbr, &
               chat01 => conn%chat01, chati0 => conn%chati0, &
               chat1j => conn%chat1j)
      call matrix_sln%add_value_pos(idxglo(ii00), -chat01)
      call matrix_sln%add_value_pos(idxglo(ii01), chat01)
      call matrix_sln%add_value_pos(idxglo(ii11), -chat01)
      call matrix_sln%add_value_pos(idxglo(ii10), chat01)
      if (this%ixt3d == 1) then
        call this%xt3d_amat_nbrs(nodes, n, ii00, nnbr0, nja, matrix_sln, &
                                 inbr0, idxglo, chati0)
        call this%xt3d_amat_nbrnbrs(nodes, n, m, ii01, nnbr1, nja, matrix_sln, &
                                    inbr1, idxglo, chat1j)
        call this%xt3d_amat_nbrs(nodes, m, ii11, nnbr1, nja, matrix_sln, &
                                 inbr1, idxglo, chat1j)
        call this%xt3d_amat_nbrnbrs(nodes, m, n, ii10, nnbr0, nja, matrix_sln, &
                                    inbr0, idxglo, chati0)
      else
        call this%xt3d_rhs(nodes, n, m, nnbr0, inbr0, chati0, hnew, rhs)
        call this%xt3d_rhs(nodes, m, n, nnbr1, inbr1, chat1j, hnew, rhs)
      end if
    end associate
  end subroutine xt3d_assemble

  !> @brief Load neighbor list for a cell.
  !<
  subroutine xt3d_load_inbr(this, n, nnbr, inbr)
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B) :: n, nnbr
    integer(I4B), dimension(this%nbrmax) :: inbr
    ! -- local
    integer(I4B) :: il, ii, jj
    !
    ! -- Load neighbors of cell. Set cell numbers for inactive
    !    neighbors to zero so xt3d knows to ignore them.
    do il = 1, nnbr
      ii = il + this%dis%con%ia(n)
      jj = this%dis%con%ja(ii)
      if (this%ibound(jj) .ne. 0) then
        inbr(il) = jj
      else
        inbr(il) = 0
      end if
    end do
  end subroutine xt3d_load_inbr

  !> @brief Add contributions from neighbors to amat.
  !<
  subroutine xt3d_amat_nbrs(this, nodes, n, idiag, nnbr, nja, &
                            matrix_sln, inbr, idxglo, chat)
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B), intent(in) :: nodes
    integer(I4B) :: n, idiag, nnbr, nja
    class(MatrixBaseType), pointer :: matrix_sln
    integer(I4B), dimension(this%nbrmax) :: inbr
    integer(I4B), intent(in), dimension(nja) :: idxglo
    real(DP), dimension(this%nbrmax) :: chat
    ! -- local
    integer(I4B) :: iil, iii
    !
    do iil = 1, nnbr
      if (inbr(iil) .ne. 0) then
        iii = this%dis%con%ia(n) + iil
        call matrix_sln%add_value_pos(idxglo(idiag), -chat(iil))
        call matrix_sln%add_value_pos(idxglo(iii), chat(iil))
      end if
    end do
  end subroutine xt3d_amat_nbrs

  !> @brief Add contributions from neighbors of neighbor to amat.
  !<
  subroutine xt3d_amat_nbrnbrs(this, nodes, n, m, ii01, nnbr, nja, &
                               matrix_sln, inbr, idxglo, chat)
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B), intent(in) :: nodes
    integer(I4B) :: n, m, ii01, nnbr, nja
    class(MatrixBaseType), pointer :: matrix_sln
    integer(I4B), dimension(this%nbrmax) :: inbr
    integer(I4B), intent(in), dimension(nja) :: idxglo
    real(DP), dimension(this%nbrmax) :: chat
    ! -- local
    integer(I4B) :: iil, iii, jjj, iixjjj, iijjj
    !
    do iil = 1, nnbr
      if (inbr(iil) .ne. 0) then
        call matrix_sln%add_value_pos(idxglo(ii01), chat(iil))
        iii = this%dis%con%ia(m) + iil
        jjj = this%dis%con%ja(iii)
        call this%xt3d_get_iinmx(n, jjj, iixjjj)
        if (iixjjj .ne. 0) then
          call matrix_sln%add_value_pos(this%idxglox(iixjjj), -chat(iil))
        else
          call this%xt3d_get_iinm(n, jjj, iijjj)
          call matrix_sln%add_value_pos(idxglo(iijjj), -chat(iil))
        end if
      end if
    end do
  end subroutine xt3d_amat_nbrnbrs

  !> @brief Add contributions from neighbors to amatpc.
  !<
  subroutine xt3d_amatpc_nbrs(this, nodes, n, idiag, nnbr, inbr, chat)
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B), intent(in) :: nodes
    integer(I4B) :: n, idiag, nnbr
    integer(I4B), dimension(this%nbrmax) :: inbr
    real(DP), dimension(this%nbrmax) :: chat
    ! -- local
    integer(I4B) :: iil, iii
    !
    do iil = 1, nnbr
      iii = this%dis%con%ia(n) + iil
      this%amatpc(idiag) = this%amatpc(idiag) - chat(iil)
      this%amatpc(iii) = this%amatpc(iii) + chat(iil)
    end do
  end subroutine xt3d_amatpc_nbrs

  !> @brief Add contributions from neighbors of neighbor to amatpc and amatpcx
  !<
  subroutine xt3d_amatpcx_nbrnbrs(this, nodes, n, m, ii01, nnbr, inbr, chat)
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B), intent(in) :: nodes
    integer(I4B) :: n, m, ii01, nnbr
    integer(I4B), dimension(this%nbrmax) :: inbr
    real(DP), dimension(this%nbrmax) :: chat
    ! -- local
    integer(I4B) :: iil, iii, jjj, iixjjj, iijjj
    !
    do iil = 1, nnbr
      this%amatpc(ii01) = this%amatpc(ii01) + chat(iil)
      iii = this%dis%con%ia(m) + iil
      jjj = this%dis%con%ja(iii)
      call this%xt3d_get_iinmx(n, jjj, iixjjj)
      if (iixjjj .ne. 0) then
        this%amatpcx(iixjjj) = this%amatpcx(iixjjj) - chat(iil)
      else
        call this%xt3d_get_iinm(n, jjj, iijjj)
        this%amatpc(iijjj) = this%amatpc(iijjj) - chat(iil)
      end if
    end do
  end subroutine xt3d_amatpcx_nbrnbrs

  !> @brief Get position of n-m connection in ja array (return 0 if not
  !! connected)
  !<
  subroutine xt3d_get_iinm(this, n, m, iinm)
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B) :: n, m, iinm
    ! -- local
    integer(I4B) :: ii, jj
    !
    iinm = 0
    do ii = this%dis%con%ia(n), this%dis%con%ia(n + 1) - 1
      jj = this%dis%con%ja(ii)
      if (jj .eq. m) then
        iinm = ii
        exit
      end if
    end do
  end subroutine xt3d_get_iinm

  !> @brief Get position of n-m "extended connection" in jax array (return 0 if
  !! not connected)
  !<
  subroutine xt3d_get_iinmx(this, n, m, iinmx)
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B) :: n, m, iinmx
    ! -- local
    integer(I4B) :: iix, jjx
    !
    iinmx = 0
    do iix = this%iax(n), this%iax(n + 1) - 1
      jjx = this%jax(iix)
      if (jjx .eq. m) then
        iinmx = iix
        exit
      end if
    end do
  end subroutine xt3d_get_iinmx

  !> @brief Add contributions to rhs.
  !<
  subroutine xt3d_rhs(this, nodes, n, m, nnbr, inbr, chat, hnew, &
                      rhs)
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B), intent(in) :: nodes
    integer(I4B) :: n, m, nnbr
    integer(I4B), dimension(this%nbrmax) :: inbr
    real(DP), dimension(this%nbrmax) :: chat
    real(DP), intent(inout), dimension(nodes) :: hnew, rhs
    ! -- local
    integer(I4B) :: iil, iii, jjj
    real(DP) :: term
    !
    do iil = 1, nnbr
      if (inbr(iil) .ne. 0) then
        iii = iil + this%dis%con%ia(n)
        jjj = this%dis%con%ja(iii)
        term = chat(iil) * (hnew(jjj) - hnew(n))
        rhs(n) = rhs(n) - term
        rhs(m) = rhs(m) + term
      end if
    end do
  end subroutine xt3d_rhs

  !> @brief Add contributions to flow from neighbors
  !<
  subroutine xt3d_qnbrs(this, nodes, n, m, nnbr, inbr, chat, hnew, &
                        qnbrs)
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B), intent(in) :: nodes
    integer(I4B) :: n, m, nnbr
    integer(I4B), dimension(this%nbrmax) :: inbr
    real(DP) :: qnbrs
    real(DP), dimension(this%nbrmax) :: chat
    real(DP), intent(inout), dimension(nodes) :: hnew
    ! -- local
    integer(I4B) :: iil, iii, jjj
    real(DP) :: term
    !
    qnbrs = 0d0
    do iil = 1, nnbr
      if (inbr(iil) .ne. 0) then
        iii = iil + this%dis%con%ia(n)
        jjj = this%dis%con%ja(iii)
        term = chat(iil) * (hnew(jjj) - hnew(n))
        qnbrs = qnbrs + term
      end if
    end do
  end subroutine xt3d_qnbrs

  !> @brief Fill rmat array for cell n.
  !!
  !!   angle1, 2, and 3 must be in radians.
  !<
  subroutine xt3d_fillrmatck(this, n)
    ! -- dummy
    class(Xt3dType) :: this
    integer(I4B), intent(in) :: n
    ! -- local
    real(DP) :: ang1, ang2, ang3, ang2d, ang3d
    real(DP) :: s1, c1, s2, c2, s3, c3
    !
    if (this%nozee) then
      ang2d = 0d0
      ang3d = 0d0
      ang1 = this%angle1(n)
      ang2 = 0d0
      ang3 = 0d0
    else
      ang1 = this%angle1(n)
      ang2 = this%angle2(n)
      ang3 = this%angle3(n)
    end if
    s1 = sin(ang1)
    c1 = cos(ang1)
    s2 = sin(ang2)
    c2 = cos(ang2)
    s3 = sin(ang3)
    c3 = cos(ang3)
    this%rmatck(1, 1) = c1 * c2
    this%rmatck(1, 2) = c1 * s2 * s3 - s1 * c3
    this%rmatck(1, 3) = -c1 * s2 * c3 - s1 * s3
    this%rmatck(2, 1) = s1 * c2
    this%rmatck(2, 2) = s1 * s2 * s3 + c1 * c3
    this%rmatck(2, 3) = -s1 * s2 * c3 + c1 * s3
    this%rmatck(3, 1) = s2
    this%rmatck(3, 2) = -c2 * s3
    this%rmatck(3, 3) = c2 * c3
  end subroutine xt3d_fillrmatck

end module Xt3dModule
