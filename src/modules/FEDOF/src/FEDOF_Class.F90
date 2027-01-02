! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
! Vikas Sharma, Ph.D., vickysharma0812@gmail.com
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Finite element degrees of freedom
!
! This module defines `FEDOF_`, the degrees of freedom of a finite element
! space on a domain. It also defines `FEDOFPointer_` and `FEDOFSetSparsity`.

MODULE FEDOF_Class
USE AbstractDomain_Class, ONLY: AbstractDomain_
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractFE_Class, ONLY: AbstractFEPointer_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: CellFEWorkData_
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: FaceFEWorkData_
USE BaseType, ONLY: JumpFEWorkData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemshapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE

PUBLIC :: FEDOF_
PUBLIC :: FEDOFPointer_
PUBLIC :: FEDOFSetSparsity

!----------------------------------------------------------------------------
!                                                                   FEDOF_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Finite element degrees of freedom
!
! `FEDOF_` numbers the degrees of freedom (DOFs) of a finite element space.
! The space lives on the mesh of dimension `nsd` of a domain.
! The object also holds one finite element for each element topology of
! the mesh.
!
! H1 numbering:
!
! - Vertex DOFs come first. They take the numbers `1:tNodes`, following
!   the mesh-local vertex numbers.
! - Edge, face and cell-interior blocks follow, in this order.
! - Each block follows the increasing mesh entity number. The visiting
!   order of the cells does not matter.
! - In 2D, the interior DOFs of a line belong to the face. The edge block
!   is empty.
!
! Offsets:
!
! - `edgeIA`, `faceIA` and `cellIA` are cumulative offsets. They are not
!   CSR column indices.
! - Entity `i` owns the DOFs `IA(i):IA(i+1)-1`.
! - Two equal adjacent offsets mean that the entity owns no DOFs.
! - The last cell offset is `tdof+1`.
!
! Broken spaces:
!
! - A space is a broken space when `isBrokenSpace` is true and
!   `baseContinuity` is `"H1"`.
! - Each cell owns its own block of DOFs, the complete local basis.
! - Vertices, edges and faces own no DOFs.
! - The block size is the full basis size of the element type at the cell
!   order. This holds for constant cells too.
!
! Orders:
!
! - `cellOrder(iel)` is the order of the local element `iel`.
! - For H1, a face or edge uses the minimum order of the cells around it.
! - Hierarchical H1 in 2D keeps these entity orders when `SetFE`
!   configures the shared finite element.
!
! Finite elements:
!
! - `fe(ii)` is the finite element of element topology `ii`.
! - `SetFE` sets the orders and orientations of `fe` for one element.
!
! The object keeps `baseContinuity` in upper case. Its values are
! `"H1"`, `"HC"` and `"HD"`.
! It also keeps `baseInterpolation` in upper case. Examples are `"LAGR"`
! and `"HIER"`.
!
! Changes:
!   - 2026-10-30: Define entity-ordered cumulative H1 DOF offsets.
!   - 2026-10-30: Preserve variable hierarchical H1 entity orders in 2D.
!   - 2026-11-02: `isBrokenSpace` selects broken spaces, not a DG
!     `baseContinuity`
!
! See also: [[obj_Initiate1]], [[obj_GetConnectivity]]

TYPE :: FEDOF_
  PRIVATE
  LOGICAL(LGT) :: isLagrange = math%no
  !! True when `baseInterpolation` is Lagrange
  LOGICAL(LGT) :: isinit = math%no
  !! True after `Initiate` has run
  LOGICAL(LGT) :: isMaxConSet = math%no
  !! True after `GetMaxTotalConnectivity` has computed `maxCon`
  LOGICAL(LGT) :: isMaxQuadPointSet = math%no
  !! True after `GetMaxTotalQuadraturePoints` has computed
  !! `maxQuadPoint`
  LOGICAL(LGT) :: isSumElemTotalDOFSet = math%no
  !! True after `GetSumElemTotalDOF` has computed `sumElemTotalDOF`
  LOGICAL(LGT) :: isTotalActiveCellsSet = math%no
  !! True after `GetTotalActiveCells` has computed `tActiveCells`
  !! (lazy computing)
  LOGICAL(LGT) :: isBrokenSpace = math%no
  !! True for a broken space. All DOFs then belong to cells.
  LOGICAL(LGT) :: ownFePointers = math%no
  !! True if this object made the finite elements, through `Initiate` or
  !! `ImportFromToml`. `Deallocate` then frees them. It is false for a
  !! copy, which shares the finite elements of its source.
  INTEGER(I4B) :: tdof = math%zero_i
  !! Total number of degrees of freedom
  INTEGER(I4B) :: tNodes = math%zero_i
  !! Shared vertex DOF count: H1 mesh vertices, zero for a broken space
  INTEGER(I4B) :: tEdges = math%zero_i
  !! Total number of edges
  INTEGER(I4B) :: tFaces = math%zero_i
  !! Total number of faces
  INTEGER(I4B) :: tCells = math%zero_i
  !! Total number of cells
  INTEGER(I4B) :: maxCon = math%zero_i
  !! maximum number of connectivity
  INTEGER(I4B) :: sumElemTotalDOF = math%zero_i
  !! sum of the total degrees of freedom of the active elements;
  !! this helps DGM. `GetSumElemTotalDOF` computes and caches it.
  INTEGER(I4B) :: tActiveCells = math%zero_i
  !! total number of active cells in FEDOF and mesh.
  INTEGER(I4B) :: maxQuadPoint = math%zero_i
  !! maximum number of quadrature points
  CHARACTER(2) :: baseContinuity = "H1"
  !! continuity or conformity of basis defined on reference
  !! element. The values are
  !! H1, HCurl, HDiv (a broken space is H1 with `isBrokenSpace` true)
  CHARACTER(4) :: baseInterpolation = "LAGR"
  !! Type of basis functions used for interpolation on reference
  !! element. The values are:
  !! LAGR for Lagrange,
  !! HIER for hierarchical,
  !! ORTHO for orthogonal,
  !! HERM for Hermite,
  !! SERE for serendipity.
  INTEGER(INT8) :: scaleForQuadOrder = 2_INT8
  !! Scale for quadrature order
  !! Quadrature order = element order * `scaleForQuadOrder`
  !! The FEDOF uses it to build the quadrature points
  INTEGER(INT8) :: maxCellOrder = 0_INT8
  !! maximum value of cell order
  INTEGER(INT8) :: maxFaceOrder = 0_INT8
  !! maximum value of face order
  INTEGER(INT8) :: maxEdgeOrder = 0_INT8
  !! maximum value of edge order
  INTEGER(INT8), ALLOCATABLE :: cellOrder(:)
  !! Order of each cell
  !! The size of `cellOrder` is `tCells`.
  !! To read the order of an element, convert its global element
  !! number to the local element number.
  !! Then use the local number as the index of `cellOrder`.
  INTEGER(INT8), ALLOCATABLE :: faceOrder(:)
  !! order of each face
  INTEGER(INT8), ALLOCATABLE :: edgeOrder(:)
  !! order of each edge
  INTEGER(I4B), ALLOCATABLE :: edgeIA(:)
  !! Edge-interior DOF offsets, size `tEdges+1`. Edge `i` owns
  !! `edgeIA(i):edgeIA(i+1)-1`. The first offset is `tNodes+1`.
  INTEGER(I4B), ALLOCATABLE :: faceIA(:)
  !! Face-interior DOF offsets, size `tFaces+1`. Face `i` owns
  !! `faceIA(i):faceIA(i+1)-1`. The first offset is the last edge offset.
  INTEGER(I4B), ALLOCATABLE :: cellIA(:)
  !! Cell DOF offsets, size `tCells+1`. Local cell `i` owns
  !! `cellIA(i):cellIA(i+1)-1`. The first offset is the last face offset.
  !! The last offset `cellIA(tCells+1)` is `tdof+1`.
  !! Empty ranges have equal offsets.
  !! A broken space stores the full local basis here.
  !! H1 stores cell interiors.
  TYPE(AbstractFEPointer_) :: fe(8)
  !! pointer to finite element object
  !! point, line, triangle, quadrangle, tetrahedron, hexahedron, prism,
  !! pyramid
  CLASS(AbstractMesh_), POINTER :: mesh => NULL()
  !! Pointer to the mesh of dimension nsd of the domain
  CLASS(AbstractDomain_), POINTER :: dom => NULL()
  !! Pointer to the domain

CONTAINS
  !@ConstructorMethods
  PROCEDURE, PRIVATE, PASS(obj) :: Initiate1 => obj_Initiate1
  !! Initiate a FEDOF with the same order on all cells
  PROCEDURE, PRIVATE, PASS(obj) :: Initiate2 => obj_Initiate2
  !! Initiate a FEDOF with an order for each cell
  PROCEDURE, PRIVATE, PASS(obj) :: Initiate3 => obj_Initiate3
  !! Initiate a FEDOF from a table of element numbers and orders
  GENERIC, PUBLIC :: Initiate => Initiate1, Initiate2, Initiate3
  !! Initiate the FEDOF
  PROCEDURE, PUBLIC, PASS(obj) :: InitiateBrokenLagrangeFedofForVTK => &
    obj_InitiateBrokenLagrangeFedofForVTK
  !! Initiate Broken Lagrange FEDOF for VTK
  PROCEDURE, PRIVATE, PASS(obj) :: AllocateSizes => obj_AllocateSizes
  !! Allocate the order and degree of freedom arrays
  PROCEDURE, PRIVATE, PASS(obj) :: Set => obj_Set
  !! Set the DOF numbering and the entity offsets by conformity
  PROCEDURE, PRIVATE, PASS(obj) :: SetFedofForH1 => obj_SetFedofForH1
  !! Set the DOF numbering and the entity offsets for H1 conformity
  PROCEDURE, PRIVATE, PASS(obj) :: SetFedofForH1Broken => &
    obj_SetFedofForH1Broken
  !! Set the DOF numbering and the cell offsets for broken H1 spaces
  PROCEDURE, PUBLIC, PASS(obj) :: Copy => obj_Copy
  !! Copy a FEDOF
  GENERIC, PUBLIC :: ASSIGNMENT(=) => Copy
  !! Copy a FEDOF (obj = obj2)
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the FEDOF
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! Return true after `Initiate` has run

  !@SetMethods
  PROCEDURE, PRIVATE, PASS(obj) :: SetCellOrder => obj_SetCellOrder
  !! Set the order of the cells
  PROCEDURE, PRIVATE, PASS(obj) :: SetFaceOrder => obj_SetFaceOrder
  !! Set the order of the faces
  PROCEDURE, PRIVATE, PASS(obj) :: SetEdgeOrder => obj_SetEdgeOrder
  !! Set the order of the edges
  PROCEDURE, PUBLIC, PASS(obj) :: SetFE => obj_SetFE
  !! Configure the shared FE, preserving hierarchical H1 entity orders in 2D

  !@IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the FEDOF
  PROCEDURE, PUBLIC, PASS(obj) :: DisplayCellOrder => &
    obj_DisplayCellOrder
  !! Display the order of the cells
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Initiate the FEDOF from a toml table
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Initiate the FEDOF from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Initiate the FEDOF from a toml table or file

  !@GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalCells => obj_GetTotalCells
  !! Get total number of cells
  PROCEDURE, PUBLIC, PASS(obj) :: GetCaseName => obj_GetCaseName
  !! Get the name of the basis case
  PROCEDURE, PUBLIC, PASS(obj) :: GetVertexDOF => obj_GetVertexDOF
  !! Get the degree of freedom of a vertex node
  PROCEDURE, PRIVATE, PASS(obj) :: GetEdgeDOF1 => obj_GetEdgeDOF1
  !! Get the degrees of freedom on an edge
  PROCEDURE, PRIVATE, PASS(obj) :: GetEdgeDOF2 => obj_GetEdgeDOF2
  !! Get the degrees of freedom on an edge of an element
  GENERIC, PUBLIC :: GetEdgeDOF => GetEdgeDOF1, GetEdgeDOF2
  !! Get the degrees of freedom on an edge
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalEdgeDOF1 => obj_GetTotalEdgeDOF1
  !! Get the number of degrees of freedom on an edge
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalEdgeDOF2 => obj_GetTotalEdgeDOF2
  !! Get the number of degrees of freedom on an edge of an element
  GENERIC, PUBLIC :: GetTotalEdgeDOF => GetTotalEdgeDOF1, GetTotalEdgeDOF2
  !! Get the number of degrees of freedom on an edge
  PROCEDURE, PRIVATE, PASS(obj) :: GetFaceDOF1 => obj_GetFaceDOF1
  !! Get the degrees of freedom on a face
  PROCEDURE, PRIVATE, PASS(obj) :: GetFaceDOF2 => obj_GetFaceDOF2
  !! Get the degrees of freedom on a face of an element
  GENERIC, PUBLIC :: GetFaceDOF => GetFaceDOF1, GetFaceDOF2
  !! Get the degrees of freedom on a face
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalFaceDOF1 => obj_GetTotalFaceDOF1
  !! Get the number of degrees of freedom on a face
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalFaceDOF2 => obj_GetTotalFaceDOF2
  !! Get the number of degrees of freedom on a face of an element
  GENERIC, PUBLIC :: GetTotalFaceDOF => GetTotalFaceDOF1, GetTotalFaceDOF2
  !! Get the number of degrees of freedom on a face
  PROCEDURE, PUBLIC, PASS(obj) :: GetCellDOF => obj_GetCellDOF
  !! Get cell-interior H1 DOFs or the full cell block of a broken space
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalCellDOF => obj_GetTotalCellDOF
  !! Get the number of degrees of freedom of a cell
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalVertexDOF => obj_GetTotalVertexDOF
  !! Get the number of vertex degrees of freedom
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalDOF1 => obj_GetTotalDOF1
  !! Get the total number of degrees of freedom
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalDOF2 => obj_GetTotalDOF2
  !! Get the number of degrees of freedom of an element
  PROCEDURE, PRIVATE, PASS(obj) :: GetTotalDOF3 => obj_GetTotalDOF3
  !! Get the number of degrees of freedom of an element for an entity
  GENERIC, PUBLIC :: GetTotalDOF => GetTotalDOF1, GetTotalDOF2, GetTotalDOF3
  !! Get the number of degrees of freedom
  PROCEDURE, PUBLIC, PASS(obj) :: GetConnectivity => obj_GetConnectivity
  !! Get element DOFs; a broken space returns the owning-cell block
  PROCEDURE, PUBLIC, PASS(obj) :: GetConnectivity_ => obj_GetConnectivity_
  !! Get element DOFs without allocation, using the first option letter
  PROCEDURE, PUBLIC, PASS(obj) :: GetFacetConnectivity_ => &
    obj_GetFacetConnectivity_
  !! Get the DOFs of a facet of an element (cell block if broken)
  PROCEDURE, PUBLIC, PASS(obj) :: GetMeshPointer => obj_GetMeshPointer
  !! Get a pointer to the mesh of the FEDOF
  PROCEDURE, PUBLIC, PASS(obj) :: GetDomainPointer => obj_GetDomainPointer
  !! Get a pointer to the domain of the FEDOF
  PROCEDURE, PUBLIC, PASS(obj) :: GetBaseInterpolation => &
    obj_GetBaseInterpolation
  !! Get the base interpolation
  PROCEDURE, PUBLIC, PASS(obj) :: GetCellOrder => obj_GetCellOrder
  !! Get the order of the cell of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetFaceOrder => obj_GetFaceOrder
  !! Get the order of the faces of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetEdgeOrder => obj_GetEdgeOrder
  !! Get the order of the edges of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetOrders => obj_GetOrders
  !! Get orders and orientations using global or local element numbering
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxTotalConnectivity => &
    obj_GetMaxTotalConnectivity
  !! Get the largest number of degrees of freedom of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalQuadraturePoints => &
    obj_GetTotalQuadraturePoints
  !! Get the number of quadrature points of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalQuadraturePoints_ => &
    obj_GetTotalQuadraturePoints_
  !! Get the number of quadrature points of every element
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxTotalQuadraturePoints => &
    obj_GetMaxTotalQuadraturePoints
  !! Get the largest number of quadrature points of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetQuadraturePointData_ => &
    obj_GetQuadraturePointData_
  !! Get the coordinates and weights of all quadrature points
  PROCEDURE, PUBLIC, PASS(obj) :: GetFEPointer => obj_GetFEPointer
  !! Get the finite element of an element
  PROCEDURE, PUBLIC, PASS(obj) :: GetSumElemTotalDOF => obj_GetSumElemTotalDOF
  !! Sum of the total DOFs of all active elements (cached)
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalActiveCells => &
    obj_GetTotalActiveCells
  !! Returns the total number of active cells in the mesh.
  PROCEDURE, PUBLIC, PASS(obj) :: GetIsBrokenSpace => obj_GetIsBrokenSpace
  !! Return true for a broken space

  !@SetSparsityMethods
  PROCEDURE, PRIVATE, PASS(obj) :: SetSparsity1 => obj_SetSparsity1
  !! Set the sparsity pattern of a matrix
  PROCEDURE, PRIVATE, PASS(obj) :: SetSparsity2 => obj_SetSparsity2
  !! Set the sparsity pattern between two FEDOF
  PROCEDURE, PRIVATE, PASS(obj) :: SetSparsity4 => obj_SetSparsity4
  !! Set the sparsity pattern between two FEDOF on the same mesh
  GENERIC, PUBLIC :: SetSparsity => SetSparsity1, SetSparsity2, &
    SetSparsity4
  !! Set the sparsity pattern of a matrix

  !@WorkDataMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetCellFEWorkData_ => &
    obj_GetCellFEWorkData_
  !! Fill CellFEWorkData_ of one cell
  PROCEDURE, PUBLIC, PASS(obj) :: GetFaceFEWorkData_ => &
    obj_GetFaceFEWorkData_
  !! Fill FaceFEWorkData_ of one face of a cell
  PROCEDURE, PUBLIC, PASS(obj) :: GetJumpFEWorkData_ => &
    obj_GetJumpFEWorkData_
  !! Fill JumpFEWorkData_ of one internal facet element
END TYPE FEDOF_

!----------------------------------------------------------------------------
!                                                             FEDOFPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Pointer to a FEDOF_
!
! `FEDOFPointer_` wraps a pointer to a [[FEDOF_]].
! Use it to build arrays of pointers to `FEDOF_` objects.
! The pointer is not associated by default.

TYPE :: FEDOFPointer_
  TYPE(FEDOF_), POINTER :: ptr => NULL()
  !! pointer to a `FEDOF_` object
END TYPE FEDOFPointer_

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Initiate a FEDOF with the same order on all cells
!
! Initiates the FEDOF with the same order `order` on all cells.
!
! The routine makes a one-entry order array and calls [[obj_Initiate2]].
! That routine does the following.
!
! 1. Deallocates `obj`.
! 2. Keeps the base continuity and the interpolation.
! 3. Keeps pointers to the domain and to its mesh of dimension `nsd`.
! 4. Sets the order of the cells, then of the faces and edges.
! 5. Numbers the degrees of freedom.
! 6. Makes one finite element for each element topology of the mesh.
!
! For a conforming space, a face or an edge takes the minimum order of
! its neighboring cells.
!
! If `isBrokenSpace` is true, each cell owns all its DOFs. The cells
! share no vertex, edge or face DOFs.
!
! @note
! A Lagrange basis needs the argument `ipType`.
! @endnote
!
! @note
! The quadrature order of a cell is always its order times
! `scaleForQuadOrder` (default 2). [[obj_SetFE]] and
! [[obj_GetMaxTotalQuadraturePoints]] set it. So `quadratureOrder`,
! `quadratureIsOrder`, `quadratureNips` and `quadratureIsNips` have no
! effect.
! @endnote
!
! Changes:
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!   - 2026-11-02: optional argument `isBrokenSpace` replaces the DG
!     `baseContinuity`
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/Initiate_test_1.F90)
!   Hierarchical and Lagrange bases, orders 1 to 4
! - [test 4](|classes|FEDOF/examples/Initiate_test_4.F90)
!   Lagrange basis of order 1
! - [test 5](|classes|FEDOF/examples/Initiate_test_5.F90)
!   Lagrange basis of order 2
!
! See also: [[obj_Initiate2]], [[obj_Initiate3]], [[obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate1( &
    obj, order, dom, baseContinuity, baseInterpolation, isBrokenSpace, &
    feType, ipType, basisType, alpha, beta, lambda, dofType, transformType, &
    quadratureIsHomogeneous, quadratureType, quadratureOrder, &
    quadratureIsOrder, quadratureNips, quadratureIsNips, quadratureAlpha, &
    quadratureBeta, quadratureLambda)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: order
    !! order of all cells
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! domain; the FEDOF uses its mesh of dimension nsd
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis: H1, HCurl or HDiv. The first two
    !! letters count.
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! interpolation of the basis: Lagrange, Hierarchical, Orthogonal, Hermit
    !! or Serendipity. The first four letters count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isBrokenSpace
    !! If true, the space is a broken space. Each cell owns all its DOFs.
    !! The cells share no vertex, edge or face DOFs. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: feType
    !! finite element type: scalar, vector or tensor
    INTEGER(I4B), INTENT(IN), OPTIONAL :: ipType
    !! interpolation point type; needed for Lagrange basis
    INTEGER(I4B), INTENT(IN), OPTIONAL :: basisType(:)
    !! basis used to build Lagrange polynomials; for Lagrange basis
    REAL(DFP), INTENT(IN), OPTIONAL :: alpha(:)
    !! Jacobi alpha parameter; for Lagrange basis built on Jacobi polynomials
    REAL(DFP), INTENT(IN), OPTIONAL :: beta(:)
    !! Jacobi beta parameter; for Lagrange basis built on Jacobi polynomials
    REAL(DFP), INTENT(IN), OPTIONAL :: lambda(:)
    !! Ultraspherical lambda parameter; for Lagrange basis built on
    !! Ultraspherical polynomials
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dofType(:)
    !! degree of freedom type (default nodal); size 4
    INTEGER(I4B), INTENT(IN), OPTIONAL :: transformType
    !! transformation from the reference to the physical element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: quadratureIsHomogeneous
    !! if true, all directions share the same quadrature
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureType(:)
    !! quadrature type; see `QuadratureOpt_`; size 3 (x, y, z)
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureOrder(:)
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: quadratureIsOrder
    !! no effect, as `quadratureOrder`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureNips(:)
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: quadratureIsNips
    !! no effect, as `quadratureNips`
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureAlpha(:)
    !! Jacobi alpha of the quadrature; see `QuadratureOpt_`; size 3
    !! (x, y, z)
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureBeta(:)
    !! Jacobi beta of the quadrature; see `QuadratureOpt_`; size 3
    !! (x, y, z)
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureLambda(:)
    !! Ultraspherical lambda of the quadrature; see `QuadratureOpt_`;
    !! size 3 (x, y, z)
  END SUBROUTINE obj_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Initiate a FEDOF with an order for each cell
!
! Initiates the FEDOF with a separate order for each cell.
!
! The routine does the following.
!
! 1. Deallocates `obj`.
! 2. Keeps the base continuity and the interpolation.
! 3. Keeps pointers to the domain and to its mesh of dimension `nsd`.
! 4. Sets the cell orders from `order`, then the face and edge orders.
! 5. Counts the DOFs of each entity and builds the offsets.
!    The blocks run in this order: vertices, edges, faces, cell interiors.
! 6. Makes one finite element for each element topology of the mesh.
!
! Call `SetFE` before you evaluate the finite element of a cell.
!
! If `islocal` is true, `order(ii)` is the order of the local cell `ii`.
! Otherwise it is the order of the global element `ii`. In that case
! `order` must cover the largest element number. The routine ignores
! entries of absent elements. A one-entry array gives the same order to
! every cell.
!
! For a conforming space, a face or an edge takes the minimum order of
! its neighboring cells.
!
! If `isBrokenSpace` is true, the space becomes a broken space:
!
! - Cell orders may be zero.
! - Neighboring cells may have independent orders.
! - The complete local basis of each cell goes into `cellIA`, starting
!   at DOF one.
! - `GetConnectivity` with the option `All` or `Cell` returns this block.
! - The options `Vertex`, `Edge` and `Face` return empty blocks.
! - `edgeOrder` and `faceOrder` are zero.
!
! Take hierarchical H1 on triangles and quadrangles of a linear 2D
! geometry. Each shared edge takes the lower neighboring order. Each cell
! keeps its own interior order. The cell of higher order has a reduced
! trace space. It keeps its higher-order modes on its other edges and in
! its interior. The space conforms without extra constraints.
!
! @note
! A Lagrange basis needs the argument `ipType`.
! @endnote
!
! @note
! The quadrature order of a cell is always its order times
! `scaleForQuadOrder` (default 2). [[obj_SetFE]] and
! [[obj_GetMaxTotalQuadraturePoints]] set it. So `quadratureOrder`,
! `quadratureIsOrder`, `quadratureNips` and `quadratureIsNips` have no
! effect.
! @endnote
!
! @note
! Variable-order Lagrange spaces get no extra constraints for
! conformity.
! @endnote
!
! Debug builds check that `baseInterpolation` has 4 letters or more
! and `baseContinuity` 2 letters or more.
!
! Changes:
!   - 2026-10-30: Verify minimum-order hierarchical H1 traces in 2D.
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!   - 2026-11-02: optional argument `isBrokenSpace` replaces the DG
!     `baseContinuity`
!   - 2026-11-07: Order the dummy arguments `alpha`, `beta`, `lambda`.
!   - 2026-12-22: Debug check of the length of `baseInterpolation` and
!     `baseContinuity`
!
! Formula:
!   For neighboring cells K and L sharing edge e:
!   $$ p_e=\min(p_K,p_L), \qquad n_e=p_e-1. $$
!   The interior of a triangle has $(p_K-1)(p_K-2)/2$ DOFs.
!   The interior of a quadrangle has $(p_K-1)^2$ DOFs.
!   Each vertex has one DOF.
!
! Examples
!
! - [test 2](|classes|FEDOF/examples/Initiate_test_2.F90)
!   same order on all cells, given as an array
! - [test 3](|classes|FEDOF/examples/Initiate_test_3.F90)
!   different orders on different cells
!
! See also: [[obj_SetFE]], [[obj_GetConnectivity]], [[obj_Initiate1]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate2( &
    obj, order, dom, baseContinuity, baseInterpolation, isBrokenSpace, &
    feType, ipType, basisType, alpha, beta, lambda, islocal, dofType, &
    transformType, quadratureIsHomogeneous, quadratureType, &
    quadratureOrder, quadratureIsOrder, quadratureNips, quadratureIsNips, &
    quadratureAlpha, quadratureBeta, quadratureLambda)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! order of each cell, see islocal
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! domain; the FEDOF uses its mesh of dimension nsd
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis: H1, HCurl or HDiv. The first two
    !! letters count.
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! interpolation of the basis: Lagrange, Hierarchical, Orthogonal, Hermit
    !! or Serendipity. The first four letters count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isBrokenSpace
    !! If true, the space is a broken space. Each cell owns all its DOFs.
    !! The cells share no vertex, edge or face DOFs. Default is false.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: feType
    !! finite element type: scalar, vector or tensor
    INTEGER(I4B), INTENT(IN), OPTIONAL :: ipType
    !! interpolation point type; needed for Lagrange basis
    INTEGER(I4B), INTENT(IN), OPTIONAL :: basisType(:)
    !! basis used to build Lagrange polynomials; for Lagrange basis
    REAL(DFP), INTENT(IN), OPTIONAL :: alpha(:)
    !! Jacobi alpha parameter; for Lagrange basis built on Jacobi polynomials
    REAL(DFP), INTENT(IN), OPTIONAL :: beta(:)
    !! Jacobi beta parameter; for Lagrange basis built on Jacobi polynomials
    REAL(DFP), INTENT(IN), OPTIONAL :: lambda(:)
    !! Ultraspherical lambda parameter; for Lagrange basis built on
    !! Ultraspherical polynomials
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `order(ii)` is the order of local element `ii`; else of
    !! global element `ii`; default is false
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dofType(:)
    !! degree of freedom type (default nodal); size 4
    INTEGER(I4B), INTENT(IN), OPTIONAL :: transformType
    !! transformation from the reference to the physical element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: quadratureIsHomogeneous
    !! if true, all directions share the same quadrature
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureType(:)
    !! quadrature type; see `QuadratureOpt_`; size 3 (x, y, z)
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureOrder(:)
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: quadratureIsOrder
    !! no effect, as `quadratureOrder`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureNips(:)
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: quadratureIsNips
    !! no effect, as `quadratureNips`
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureAlpha(:)
    !! Jacobi alpha of the quadrature; see `QuadratureOpt_`; size 3
    !! (x, y, z)
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureBeta(:)
    !! Jacobi beta of the quadrature; see `QuadratureOpt_`; size 3
    !! (x, y, z)
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureLambda(:)
    !! Ultraspherical lambda of the quadrature; see `QuadratureOpt_`;
    !! size 3 (x, y, z)
  END SUBROUTINE obj_Initiate2
END INTERFACE

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Initiate a FEDOF from a table of element numbers and orders
!
! Initiates the FEDOF from a table of global element numbers and orders.
!
! Column `ii` of `order` holds a global element number in `order(1, ii)`
! and its order in `order(2, ii)`. The table needs one column for each
! element of the mesh.
!
! The routine converts the table to an order for each local cell. Then
! it calls [[obj_Initiate2]] with `islocal` true.
!
! @note
! A Lagrange basis needs the argument `ipType`.
! @endnote
!
! @note
! The quadrature order of a cell is always its order times
! `scaleForQuadOrder` (default 2). [[obj_SetFE]] and
! [[obj_GetMaxTotalQuadraturePoints]] set it. So `quadratureOrder`,
! `quadratureIsOrder`, `quadratureNips` and `quadratureIsNips` have no
! effect.
! @endnote
!
! Examples
!
! - [test 6](|classes|FEDOF/examples/Initiate_test_6.F90)
!   hierarchical basis with different orders
!
! See also: [[obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate3( &
    obj, order, dom, baseContinuity, baseInterpolation, isBrokenSpace, &
    feType, ipType, basisType, alpha, beta, lambda, dofType, transformType, &
    quadratureIsHomogeneous, quadratureType, quadratureOrder, &
    quadratureIsOrder, quadratureNips, quadratureIsNips, quadratureAlpha, &
    quadratureBeta, quadratureLambda)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: order(:, :)
    !! order(1, :) global element numbers, order(2, :) their orders; one
    !! column per element
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! domain; the FEDOF uses its mesh of dimension nsd
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis: H1, HCurl or HDiv. The first two
    !! letters count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isBrokenSpace
    !! If true, the space is a broken space. Each cell owns all its DOFs.
    !! The cells share no vertex, edge or face DOFs. Default is false.
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! interpolation of the basis: Lagrange, Hierarchical, Orthogonal, Hermit
    !! or Serendipity. The first four letters count.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: feType
    !! finite element type: scalar, vector or tensor
    INTEGER(I4B), INTENT(IN), OPTIONAL :: ipType
    !! interpolation point type; needed for Lagrange basis
    INTEGER(I4B), INTENT(IN), OPTIONAL :: basisType(:)
    !! basis used to build Lagrange polynomials; for Lagrange basis
    REAL(DFP), INTENT(IN), OPTIONAL :: alpha(:)
    !! Jacobi alpha parameter; for Lagrange basis built on Jacobi polynomials
    REAL(DFP), INTENT(IN), OPTIONAL :: beta(:)
    !! Jacobi beta parameter; for Lagrange basis built on Jacobi polynomials
    REAL(DFP), INTENT(IN), OPTIONAL :: lambda(:)
    !! Ultraspherical lambda parameter; for Lagrange basis built on
    !! Ultraspherical polynomials
    INTEGER(I4B), INTENT(IN), OPTIONAL :: dofType(:)
    !! degree of freedom type (default nodal); size 4
    INTEGER(I4B), INTENT(IN), OPTIONAL :: transformType
    !! transformation from the reference to the physical element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: quadratureIsHomogeneous
    !! if true, all directions share the same quadrature
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureType(:)
    !! quadrature type; see `QuadratureOpt_`; size 3 (x, y, z)
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureOrder(:)
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: quadratureIsOrder
    !! no effect, as `quadratureOrder`
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureNips(:)
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: quadratureIsNips
    !! no effect, as `quadratureNips`
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureAlpha(:)
    !! Jacobi alpha of the quadrature; see `QuadratureOpt_`; size 3
    !! (x, y, z)
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureBeta(:)
    !! Jacobi beta of the quadrature; see `QuadratureOpt_`; size 3
    !! (x, y, z)
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureLambda(:)
    !! Ultraspherical lambda of the quadrature; see `QuadratureOpt_`;
    !! size 3 (x, y, z)
  END SUBROUTINE obj_Initiate3
END INTERFACE

!----------------------------------------------------------------------------
!                       InitiateBrokenLagrangeFedofForVTK@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-12
! summary: Initiate broken lagrange fedof for creating vtk fields
!
! Initiates `obj` as a broken Lagrange FEDOF built from `from`.
! Use it to write the fields of `from` to a VTK file.
!
! The new FEDOF has these properties.
!
! - It lives on the same domain as `from`.
! - It uses the cell orders of `from`.
! - It is a broken H1 space with Lagrange interpolation.
! - Its interpolation points are equidistant.
! - Its basis type is monomial.
!
! Each cell owns the complete Lagrange basis of its order. Inactive cells
! own no DOFs.
!
! Changes:
!   - 2026-12-21: Every active cell keeps its order when another cell is
!     inactive.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/InitiateBrokenLagrangeFedofForVTK_test_1.F90)
!   hierarchical `from` with different cell orders
! - [test 2](|classes|FEDOF/examples/InitiateBrokenLagrangeFedofForVTK_test_2.F90)
!   mesh with an inactive cell
!
! See also: [[obj_Initiate2]]

INTERFACE
  MODULE SUBROUTINE obj_InitiateBrokenLagrangeFedofForVTK(obj, from)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object to initiate
    CLASS(FEDOF_), INTENT(INOUT) :: from
    !! initiated FEDOF that gives the domain and the cell orders
  END SUBROUTINE obj_InitiateBrokenLagrangeFedofForVTK
END INTERFACE

!----------------------------------------------------------------------------
!                                           AllocateSizes@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-06
! summary: Allocate the order and degree of freedom arrays
!
! Allocates the order arrays and the offset arrays of `obj`.
! `Initiate` calls it. It is a private method.
!
! The routine does the following.
!
! 1. For a 3D mesh, asks the mesh to number its edges. The mesh does not
!    do this by itself. Nothing happens if the mesh numbered them before.
! 2. Reads the number of edges, faces and cells of the mesh.
! 3. Sets `tNodes` to the number of vertex nodes of the mesh. For a
!    broken space it is zero, because cells share no vertex DOF.
! 4. Allocates `cellOrder`, `faceOrder` and `edgeOrder`, one entry for
!    each cell, face and edge.
! 5. Allocates `edgeIA`, `faceIA` and `cellIA`. Each has one entry more
!    than the number of entities.
!
! The mesh still gives the vertex, edge and face topology of a broken
! space.
!
! Changes:
!   - 2026-10-29: initiate the edge connectivity of a 3D mesh
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!
! See also: [[obj_Set]]

INTERFACE
  MODULE SUBROUTINE obj_AllocateSizes(obj)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
  END SUBROUTINE obj_AllocateSizes
END INTERFACE

!----------------------------------------------------------------------------
!                                                     Set@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-06
! summary: Dispatch DOF numbering according to the continuity of the space
!
! Numbers the DOFs of `obj` and builds the offsets `edgeIA`, `faceIA`
! and `cellIA`.
! `Initiate` calls it. It is a private method.
!
! If `isBrokenSpace` is true, the routine calls [[obj_SetFedofForH1Broken]].
! Otherwise it calls [[obj_SetFedofForH1]]. Both routines set `tdof`.
! Both also reset the cached values that depend on the DOF layout.
!
! In a broken space:
!
! - Vertices, edges and faces own no DOFs.
! - Each active cell owns the full basis of its element type at the cell
!   order. A triangle has $(p+1)(p+2)/2$ DOFs. A quadrangle has $(p+1)^2$.
! - The cell blocks start at one and follow the local cell order.
! - An inactive cell owns no DOFs.
!
! In an H1 space:
!
! 1. The routine loops over the active cells. It counts the DOFs of each
!    edge, face and cell once. The count depends on the order, the
!    continuity and the interpolation.
! 2. An entity with no active cell around it owns no interior DOFs.
! 3. The routine adds up the counts in the order of the entity numbers.
!    The offsets start after the vertex block.
!
! On a linear 2D geometry, the edge block of an H1 space is empty. A
! face is a line and has `p-1` interior DOFs. A triangle has
! $(p-1)(p-2)/2$ interior DOFs. A quadrangle has $(p-1)^2$.
!
! @note
! Every mesh vertex keeps its DOF in an H1 space, even if all cells
! around it are inactive.
! @endnote
!
! Changes:
!   - 2026-10-30: Separate entity counting from cumulative numbering.
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!   - 2026-10-30: Rename to Set and delegate H1 and DG numbering to helpers.
!   - 2026-11-02: `isBrokenSpace` chooses the broken numbering
!
! Formula:
!   For entity counts $m_i$ and the first DOF $b$ of a block:
!   $$ I_1=b, \qquad I_{i+1}=I_i+m_i. $$
!   In H1, the edge block starts at $N_v+1$. The face block starts at the
!   last edge offset. The cell block starts at the last face offset.
!   A broken space has $N_v=0$ shared vertex DOFs. Its cell block
!   starts at one.
!   The total DOF count is the last cell offset minus one.
!
! See also: [[obj_AllocateSizes]], [[obj_Initiate1]],
! [[obj_SetFedofForH1Broken]], [[obj_SetFedofForH1]]

INTERFACE
  MODULE SUBROUTINE obj_Set(obj)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
  END SUBROUTINE obj_Set
END INTERFACE

!----------------------------------------------------------------------------
!                                           SetFedofForH1@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-30
! summary: Set edgeIA, faceIA, cellIA for H1 conformity
!
! Numbers the DOFs of an H1 space and sets `edgeIA`, `faceIA` and
! `cellIA`.
!
! The routine does the following.
!
! 1. Counts the interior DOFs of each edge, face and cell once.
!    Inactive cells do not count.
! 2. Builds the offsets by increasing entity number, after the shared
!    vertex DOFs.
! 3. Sets `tdof` from the last cell offset.
! 4. Resets the cached values that depend on the DOF layout.
!
! An entity with no active cell around it has an empty range.
!
! [[obj_Set]] calls this routine. Set the cell, face and edge orders
! before.
!
! See also: [[obj_SetFedofForH1Broken]], [[obj_AllocateSizes]]
!
INTERFACE
  MODULE SUBROUTINE obj_SetFedofForH1(obj)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
  END SUBROUTINE obj_SetFedofForH1
END INTERFACE

!----------------------------------------------------------------------------
!                                     SetFedofForH1Broken@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-30
! summary: Set edgeIA, faceIA, cellIA for H1 broken spaces
!
! Numbers the DOFs of a broken H1 space and sets `edgeIA`, `faceIA` and
! `cellIA`.
!
! The routine does the following.
!
! 1. Counts the complete basis of each active cell. The count depends on
!    the element type, the cell order and the interpolation.
! 2. Builds one block of DOFs for each cell, in local cell order,
!    starting at one. The blocks do not overlap.
! 3. Sets every edge and face offset to one. The shared blocks are empty.
! 4. Sets `tdof` from the last cell offset.
! 5. Resets the cached values that depend on the DOF layout.
!
! An inactive cell has an empty range.
!
! [[obj_Set]] calls this routine when `isBrokenSpace` is true. Set the
! cell orders before. `tNodes` is zero in a broken space, so mesh
! vertices own no DOFs.
!
! See also: [[obj_SetFedofForH1]], [[obj_AllocateSizes]]
!
INTERFACE
  MODULE SUBROUTINE obj_SetFedofForH1Broken(obj)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
  END SUBROUTINE obj_SetFedofForH1Broken
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Copy@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-23
! summary: Copy a FEDOF
!
! Copies the data of `obj2` into `obj`. The assignment `obj = obj2`
! calls this method.
!
! The copy shares the domain, the mesh and the finite elements of `obj2`.
! It copies the pointers, not the objects they point to.
!
! The routine does the following.
!
! 1. Frees the finite elements that `obj` owns. It keeps those that
!    `obj2` also points to, and `obj` stays their owner.
! 2. Copies all scalar data of `obj2`.
! 3. Copies each array that `obj2` has allocated.
!
! The routine skips an array that `obj2` has not allocated. If `obj2` is
! not initiated, `obj` keeps its old arrays.
!
! @note
! The finite elements stay owned by `obj2`. `Deallocate` of `obj` does not
! free them. Do not use `obj` after `obj2` frees them or runs `Initiate`
! again.
! @endnote
!
! Changes:
!   - 2026-11-07: Free the FE of obj; a copy does not own the FE of obj2.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/Copy_test_1.F90)
! - [test 2](|classes|FEDOF/examples/Copy_test_2.F90)
! - [test 3](|classes|FEDOF/examples/Copy_test_3.F90)
! - [test 4](|classes|FEDOF/examples/Copy_test_4.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    CLASS(FEDOF_), INTENT(IN) :: obj2
    !! FEDOF object to copy
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-20
! summary: Deallocate the FEDOF
!
! Resets `obj` to its state before `Initiate`.
!
! The routine does the following.
!
! 1. Resets all flags, counts and settings to their defaults.
! 2. Deallocates the order and offset arrays.
! 3. Nullifies the pointers to the domain and the mesh.
! 4. If `obj` owns its finite elements, deallocates and frees them.
! 5. Nullifies the pointers to the finite elements.
!
! @warning
! Pointers from `GetFEPointer` become invalid after this call when `obj`
! owns the finite elements. Copies of `obj` have the same problem.
! @endwarning
!
! Changes:
!   - 2026-11-07: Free the finite elements owned by obj.
!
! See also: [[obj_IsInitiated]], [[obj_Copy]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                              IsInitiated@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-14
! summary: Return true if the FEDOF is initiated
!
! Returns true once `Initiate` has run on `obj`.
! Returns false for a new object and after `Deallocate`.
!
! Returns:
!   ans : LOGICAL(LGT) - true after `Initiate`
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    LOGICAL(LGT) :: ans
    !! true after `Initiate` has run
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetTotalCells@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-27
! summary: Get total number of cells in fedof mesh
!
! Returns the number of cells of the mesh of the FEDOF.
! You do not need the mesh pointer.
! The count includes inactive cells. See [[obj_GetTotalActiveCells]].
!
! Returns:
!   ans : INTEGER(I4B) - total number of cells
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetTotalCells_test_1.F90)
!
! See also: [[obj_GetTotalActiveCells]]

INTERFACE
  MODULE FUNCTION obj_GetTotalCells(obj) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B) :: ans
    !! total number of cells
  END FUNCTION obj_GetTotalCells
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetCaseName@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-27
! summary: Get the name of the basis case
!
! Returns the name of the basis case as a six-letter string.
! The first two letters hold `baseContinuity`. The last four hold
! `baseInterpolation`. Examples are `H1LAGR` and `H1HIER`.
!
! Returns:
!   ans : CHARACTER(6) - base continuity and base interpolation
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetCaseName_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetCaseName(obj) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    CHARACTER(6) :: ans
    !! base continuity and base interpolation
  END FUNCTION obj_GetCaseName
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Get the degrees of freedom of an element
!
! Returns the degree of freedom numbers of an element.
! The function allocates the result.
!
! The argument `opt` selects the DOFs. The routine reads the first
! letter of `opt`, in either case, and ignores the rest.
!
! - `Vertex`, `Edge`, `Face` or `Cell` returns the DOFs of that entity.
! - `All` returns vertex, edge, face and cell DOFs, in this order.
!
! You can give a global element number or a local one; see `islocal`.
!
! In a broken space, `All` and `Cell` return the complete block of the
! owning cell. The block is contiguous. `Vertex`, `Edge` and `Face`
! return empty arrays, because these entities own no shared DOFs.
!
! Changes:
!   - 2026-10-30: Accept long connectivity options consistently.
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!
! Returns:
!   ans(:): Allocated array of the selected element DOF numbers.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetConnectivity_test_1.F90)
! - [test 2](|classes|FEDOF/examples/GetConnectivity_test_2.F90)
! - [test 3](|classes|FEDOF/examples/GetConnectivity_test_3.F90)
! - [test 4](|classes|FEDOF/examples/GetConnectivity_test_4.F90)
! - [test 5](|classes|FEDOF/examples/GetConnectivity_test_5.F90)
!   broken space of triangles
! - [test 6](|classes|FEDOF/examples/GetConnectivity_test_6.F90)
!
! See also: [[obj_GetConnectivity_]], [[obj_GetTotalDOF3]]

INTERFACE
  MODULE FUNCTION obj_GetConnectivity(obj, opt, globalElement, islocal) &
    RESULT(ans)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    CHARACTER(*), INTENT(IN) :: opt
    !! which degrees of freedom: Vertex, Edge, Face, Cell or All. The
    !! first letter counts.
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a mesh-local element number; default
    !! false
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! degree of freedom numbers of the element
  END FUNCTION obj_GetConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetConnectivity_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Get element degrees of freedom without allocation
!
! Writes the degree of freedom numbers of an element into `ans`.
! It returns the same DOFs as [[obj_GetConnectivity]], but it does not
! allocate memory.
!
! The routine reads the first letter of `opt` and ignores the rest.
! The caller must provide an `ans` large enough for the chosen entries.
! `GetTotalDOF` gives the size for the same element and option.
! The routine writes `ans(1:tsize)` and leaves the rest of `ans`
! unchanged.
!
! In a broken space, `All` and `Cell` write the complete block of the
! owning cell. `Vertex`, `Edge` and `Face` write nothing and set `tsize`
! to zero.
!
! Changes:
!   - 2026-10-30: Accept long connectivity options consistently.
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetConnectivity_test_1.F90)
! - [test 2](|classes|FEDOF/examples/GetConnectivity_test_2.F90)
! - [test 3](|classes|FEDOF/examples/GetConnectivity_test_3.F90)
! - [test 4](|classes|FEDOF/examples/GetConnectivity_test_4.F90)
! - [test 5](|classes|FEDOF/examples/GetConnectivity_test_5.F90)
! - [test 6](|classes|FEDOF/examples/GetConnectivity_test_6.F90)
!
! See also: [[obj_GetConnectivity]], [[obj_GetOrders]]

INTERFACE
  MODULE SUBROUTINE obj_GetConnectivity_(obj, ans, tsize, opt, &
                                         globalElement, islocal)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! degree of freedom numbers; capacity at least `tsize`; may be empty
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    CHARACTER(*), INTENT(IN) :: opt
    !! which degrees of freedom: Vertex, Edge, Face, Cell or All. The
    !! first letter counts.
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a mesh-local element number; default
    !! false
  END SUBROUTINE obj_GetConnectivity_
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetFacetConnectivity_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Get the degrees of freedom of a facet
!
! Writes the degree of freedom numbers of one facet of an element into
! `ans`. A facet is a face of a 3D cell or an edge of a 2D cell.
!
! For a continuous space the routine writes these DOFs in this order.
!
! 1. The DOFs of the facet vertices. These are mesh-local node numbers, as
!    in [[obj_GetConnectivity]].
! 2. The DOFs inside the edges of the facet, for a 3D cell only. The edges
!    follow the facet vertices: 1-2, 2-3, and so on.
! 3. The DOFs inside the facet.
!
! The facet functions of the finite element have the same order. The other
! nodes of a quadratic geometry own no DOF, so the routine leaves them out.
!
! In a broken space, the routine writes the complete block of the owning
! cell for every local facet. A trace needs all DOFs of the cell.
!
! The routine writes `ans(1:tsize)` and leaves the rest of `ans`
! unchanged.
!
! Changes:
!   - 2026-10-30: Convert facet mesh node identifiers to vertex DOF numbers.
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!   - 2026-11-07: Choose the owning-cell block by `isBrokenSpace`.
!   - 2026-12-21: Write the edge DOFs of a face of a 3D cell. Leave out
!     the mid-side nodes of a quadratic geometry.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetFacetConnectivity_test_1.F90)
!   facet of a quadrangle
! - [test 2](|classes|FEDOF/examples/GetFacetConnectivity_test_2.F90)
!   broken spaces
! - [test 3](|classes|FEDOF/examples/GetFacetConnectivity_test_3.F90)
!   faces of a hexahedron
! - [test 4](|classes|FEDOF/examples/GetFacetConnectivity_test_4.F90)
!   DOFs and functions of the faces of hexahedra and tetrahedra
! - [test 5](|classes|FEDOF/examples/GetFacetConnectivity_test_5.F90)
!   mesh of quadratic triangles
!
! See also: [[obj_GetConnectivity]], [[obj_GetOrders]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetConnectivity_(obj, ans, tsize, &
                                              globalElement, &
                                              localFaceNumber, islocal)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! vertex, edge and face DOFs of the facet, or the owning-cell block
    !! of a broken space. The routine writes `ans(1:tsize)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number in the element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a mesh-local element number; default
    !! false
  END SUBROUTINE obj_GetFacetConnectivity_
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetVertexDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-07
! summary: Get the degree of freedom of a vertex node
!
! Writes the degree of freedom of a mesh vertex into `ans(1)`.
!
! In an H1 space, a vertex has one DOF. Its number is the mesh-local node
! number. The routine sets `tsize` to one.
!
! In a broken space, a vertex owns no DOF. The routine sets `tsize` to
! zero and leaves `ans` unchanged. Nodal values at vertex positions
! belong to the block of the owning cell instead.
!
! Changes:
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetVertexDOF_test_1.F90)
!
! See also: [[obj_GetTotalVertexDOF]]

INTERFACE
  MODULE SUBROUTINE obj_GetVertexDOF(obj, globalNode, ans, tsize, islocal)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalNode
    !! global node number, or local node number if `islocal` is true
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! degree of freedom numbers; capacity at least `tsize`; may be empty
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! entries written: one for H1 vertices, zero for a broken space
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalNode` is a local node number; default is false
  END SUBROUTINE obj_GetVertexDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetEdgeDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-08
! summary: Get the degrees of freedom on an edge
!
! Writes the degree of freedom numbers of an edge into `ans`.
!
! The edge owns the DOFs `edgeIA(globalEdge)` to
! `edgeIA(globalEdge + 1) - 1`. The argument `globalEdge` is the edge
! number in the mesh. The routine ignores `islocal`.
!
! In a broken space, edges own no DOFs, so `tsize` is zero.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetEdgeDOF_test_1.F90)
!
! See also: [[obj_GetEdgeDOF2]], [[obj_GetTotalEdgeDOF1]]

INTERFACE
  MODULE SUBROUTINE obj_GetEdgeDOF1(obj, globalEdge, ans, tsize, islocal)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalEdge
    !! edge number in the mesh
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! degree of freedom numbers; capacity at least `tsize`; may be empty
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! not used
  END SUBROUTINE obj_GetEdgeDOF1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetEdgeDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-21
! summary: Get the degrees of freedom on an edge of an element
!
! Writes the degree of freedom numbers of one edge of an element into
! `ans`. The caller passes the local number of the edge in the element.
!
! The routine finds the mesh edge number of this edge. Then it returns the
! DOFs of that edge, as [[obj_GetEdgeDOF1]] does.
!
! In a broken space, edges own no DOFs, so `tsize` is zero.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetEdgeDOF_test_1.F90)
!
! See also: [[obj_GetEdgeDOF1]], [[obj_GetTotalEdgeDOF2]]

INTERFACE
  MODULE SUBROUTINE obj_GetEdgeDOF2(obj, globalElement, localEdgeNumber, &
                                    ans, tsize, islocal)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN) :: localEdgeNumber
    !! local edge number in the element
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! degree of freedom numbers; capacity at least `tsize`; may be empty
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetEdgeDOF2
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetTotalEdgeDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-24
! summary: Get the number of degrees of freedom on an edge
!
! Returns the number of degrees of freedom on one edge of the mesh.
!
! The count is `edgeIA(globalEdge + 1) - edgeIA(globalEdge)`.
! In a broken space, edges own no DOFs, so the count is zero.
!
! Returns:
!   ans : INTEGER(I4B) - number of degrees of freedom on the edge
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetTotalEdgeDOF_test_1.F90)
!
! See also: [[obj_GetTotalEdgeDOF2]], [[obj_GetEdgeDOF1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalEdgeDOF1(obj, globalEdge, islocal) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalEdge
    !! edge number in the mesh
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! not used
    INTEGER(I4B) :: ans
    !! number of degrees of freedom on the edge
  END FUNCTION obj_GetTotalEdgeDOF1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetTotalEdgeDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-24
! summary: Get the number of degrees of freedom on an edge of an element
!
! Returns the number of degrees of freedom on one edge of an element.
! The caller passes the local number of the edge in the element.
!
! The routine finds the mesh edge number of this edge. Then it returns the
! count of that edge, as [[obj_GetTotalEdgeDOF1]] does.
! In a broken space, the count is zero.
!
! Returns:
!   ans : INTEGER(I4B) - number of degrees of freedom on the edge
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetEdgeDOF_test_1.F90)
!
! See also: [[obj_GetTotalEdgeDOF1]], [[obj_GetEdgeDOF2]]

INTERFACE
  MODULE FUNCTION obj_GetTotalEdgeDOF2(obj, globalElement, localEdgeNumber, &
                                       islocal) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN) :: localEdgeNumber
    !! local edge number in the element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! number of degrees of freedom on the edge
  END FUNCTION obj_GetTotalEdgeDOF2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetFaceDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-21
! summary: Get the degrees of freedom on a face
!
! Writes the degree of freedom numbers of a face into `ans`.
!
! The face owns the DOFs `faceIA(globalFace)` to
! `faceIA(globalFace + 1) - 1`. The argument `globalFace` is the face
! number in the mesh. The routine ignores `islocal`.
!
! In a broken space, faces own no DOFs, so `tsize` is zero.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetFaceDOF_test_1.F90)
! - [test 2](|classes|FEDOF/examples/GetFaceDOF_test_2.F90)
! - [test 3](|classes|FEDOF/examples/GetFaceDOF_test_3.F90)
!
! See also: [[obj_GetFaceDOF2]], [[obj_GetTotalFaceDOF1]]

INTERFACE
  MODULE SUBROUTINE obj_GetFaceDOF1(obj, globalFace, ans, tsize, islocal)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalFace
    !! face number in the mesh
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! degree of freedom numbers; capacity at least `tsize`; may be empty
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! not used
  END SUBROUTINE obj_GetFaceDOF1
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetFaceDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-21
! summary: Get the degrees of freedom on a face of an element
!
! Writes the degree of freedom numbers of one face of an element into
! `ans`. The caller passes the local number of the face in the element.
!
! The routine finds the mesh face number of this face. Then it returns the
! DOFs of that face, as [[obj_GetFaceDOF1]] does.
!
! In a broken space, faces own no DOFs, so `tsize` is zero.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetFaceDOF_test_1.F90)
!
! See also: [[obj_GetFaceDOF1]], [[obj_GetTotalFaceDOF2]]

INTERFACE
  MODULE SUBROUTINE obj_GetFaceDOF2(obj, globalElement, localFaceNumber, &
                                    ans, tsize, islocal)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number in the element
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! degree of freedom numbers; capacity at least `tsize`; may be empty
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetFaceDOF2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetCellDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-08
! summary: Get the degrees of freedom inside a cell
!
! Writes the degree of freedom numbers that a cell owns into `ans`.
!
! With `iel` the local element number of the cell, the cell owns the DOFs
! `cellIA(iel)` to `cellIA(iel + 1) - 1`.
!
! In an H1 space, these are the interior DOFs of the cell.
! In a broken space, these are all DOFs of the complete local basis of the
! cell. This includes the nodal values at the vertices and on the boundary.
!
! Changes:
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetCellDOF_test_1.F90)
! - [test 2](|classes|FEDOF/examples/GetCellDOF_test_2.F90)
! - [test 3](|classes|FEDOF/examples/GetCellDOF_test_3.F90)
! - [test 4](|classes|FEDOF/examples/GetCellDOF_test_4.F90)
!
! See also: [[obj_GetTotalCellDOF]]

INTERFACE
  MODULE SUBROUTINE obj_GetCellDOF(obj, globalCell, ans, tsize, islocal)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalCell
    !! global element number of the cell, or local element number if
    !! `islocal` is true
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! degree of freedom numbers; capacity at least `tsize`; may be empty
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalCell` is a local element number; default is false
  END SUBROUTINE obj_GetCellDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetTotalCellDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-08
! summary: Get the number of degrees of freedom of a cell
!
! Returns the number of degrees of freedom that a cell owns.
!
! In an H1 space, this counts the interior DOFs of the cell.
! In a broken space, this counts the complete local basis of the cell.
! A cell of order zero then has one DOF.
!
! Changes:
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!
! Returns:
!   ans : INTEGER(I4B) - number of degrees of freedom inside the cell
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetTotalCellDOF_test_1.F90)
!
! See also: [[obj_GetCellDOF]]

INTERFACE
  MODULE FUNCTION obj_GetTotalCellDOF(obj, globalCell, islocal) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalCell
    !! global element number of the cell, or local element number if
    !! `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalCell` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! number of degrees of freedom inside the cell
  END FUNCTION obj_GetTotalCellDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetTotalFaceDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-27
! summary: Get the number of degrees of freedom on a face
!
! Returns the number of degrees of freedom on one face of the mesh.
!
! The count is `faceIA(globalFace + 1) - faceIA(globalFace)`.
! In a broken space, faces own no DOFs, so the count is zero.
!
! Returns:
!   ans : INTEGER(I4B) - number of degrees of freedom on the face
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetTotalFaceDOF_test_1.F90)
!
! See also: [[obj_GetTotalFaceDOF2]], [[obj_GetFaceDOF1]]

INTERFACE
  MODULE FUNCTION obj_GetTotalFaceDOF1(obj, globalFace, islocal) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalFace
    !! face number in the mesh
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! not used
    INTEGER(I4B) :: ans
    !! number of degrees of freedom on the face
  END FUNCTION obj_GetTotalFaceDOF1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetTotalFaceDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-27
! summary: Get the number of degrees of freedom on a face of an element
!
! Returns the number of degrees of freedom on one face of an element.
! The caller passes the local number of the face in the element.
!
! The routine finds the mesh face number of this face. Then it returns the
! count of that face, as [[obj_GetTotalFaceDOF1]] does.
! In a broken space, the count is zero.
!
! Returns:
!   ans : INTEGER(I4B) - number of degrees of freedom on the face
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetTotalFaceDOF_test_1.F90)
!
! See also: [[obj_GetTotalFaceDOF1]], [[obj_GetFaceDOF2]]

INTERFACE
  MODULE FUNCTION obj_GetTotalFaceDOF2(obj, globalElement, localFaceNumber, &
                                       islocal) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number in the element
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! number of degrees of freedom on the face
  END FUNCTION obj_GetTotalFaceDOF2
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetTotalVertexDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-29
! summary: Get the number of vertex degrees of freedom
!
! Returns the number of vertex degrees of freedom of the FEDOF.
! In an H1 space, this is the number of vertex nodes of the mesh.
!
! In a broken space, the result is zero. All nodal values belong to cell
! blocks, even when a node sits on a mesh vertex.
!
! Changes:
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!
! Returns:
!   ans : INTEGER(I4B) - number of vertex degrees of freedom
!
! See also: [[obj_GetVertexDOF]]

INTERFACE
  MODULE FUNCTION obj_GetTotalVertexDOF(obj) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B) :: ans
    !! number of vertex degrees of freedom
  END FUNCTION obj_GetTotalVertexDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetTotalDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-21
! summary: Get the total number of degrees of freedom
!
! Returns the number of degrees of freedom (DOFs) of the whole FEDOF.
! The value is the component `tdof`, which `Initiate` sets.
!
! `GetTotalDOF` is a generic method with three forms:
!
! 1. `GetTotalDOF()` returns the DOFs of the FEDOF. This is this routine.
! 2. `GetTotalDOF(globalElement)` returns the DOFs of one element.
! 3. `GetTotalDOF(globalElement, opt)` returns the DOFs of one element on
!    the chosen entities.
!
! For a broken space, the value is the sum of the basis sizes of all cells.
! The sum has no shared vertex, edge or face DOFs.
! See [[obj_GetConnectivity]] for the broken-space numbering.
!
! Changes:
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!
! Returns:
!   ans : INTEGER(I4B) - total number of degrees of freedom
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetTotalDOF_test_1.F90)
! - [test 2](|classes|FEDOF/examples/GetTotalDOF_test_2.F90)
! - [test 3](|classes|FEDOF/examples/GetTotalDOF_test_3.F90)
! - [test 4](|classes|FEDOF/examples/GetTotalDOF_test_4.F90)
! - [test 5](|classes|FEDOF/examples/GetTotalDOF_test_5.F90)
!
! See also: [[obj_GetTotalDOF2]], [[obj_GetTotalDOF3]]

INTERFACE
  MODULE FUNCTION obj_GetTotalDOF1(obj) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B) :: ans
    !! total number of degrees of freedom
  END FUNCTION obj_GetTotalDOF1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetTotalDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-21
! summary: Get the number of degrees of freedom of an element
!
! Returns the number of degrees of freedom (DOFs) of one element.
! The count adds the DOFs of the element vertices, edges, faces and cell.
!
! For a broken space, the count is the size of the block that the owning
! cell holds. The count has no shared vertex DOFs.
!
! Changes:
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!
! Returns:
!   ans : INTEGER(I4B) - number of degrees of freedom of the element
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetTotalDOF_test_1.F90)
! - [test 2](|classes|FEDOF/examples/GetTotalDOF_test_2.F90)
! - [test 3](|classes|FEDOF/examples/GetTotalDOF_test_3.F90)
! - [test 4](|classes|FEDOF/examples/GetTotalDOF_test_4.F90)
! - [test 5](|classes|FEDOF/examples/GetTotalDOF_test_5.F90)
!
! See also: [[obj_GetTotalDOF1]], [[obj_GetTotalDOF3]]

INTERFACE
  MODULE FUNCTION obj_GetTotalDOF2(obj, globalElement, islocal) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! number of degrees of freedom of the element
  END FUNCTION obj_GetTotalDOF2
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetTotalDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-21
! summary: Get the number of degrees of freedom of an element for an entity
!
! Returns the number of degrees of freedom (DOFs) that one element has on
! the entities chosen by `opt`.
!
! The first letter of `opt` selects the entities, in upper or lower case.
!
! - `V`: the vertices of the element.
! - `E`: the edges of the element.
! - `F`: the faces of the element.
! - `C`: the cell of the element.
! - `A`, or any other letter: all of the above.
!
! For a broken space, `C` and `A` return the size of the block that the
! owning cell holds. `V`, `E` and `F` return zero.
!
! Changes:
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!
! Returns:
!   ans : INTEGER(I4B) - number of degrees of freedom selected by `opt`
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetTotalDOF_test_1.F90)
! - [test 2](|classes|FEDOF/examples/GetTotalDOF_test_2.F90)
! - [test 3](|classes|FEDOF/examples/GetTotalDOF_test_3.F90)
! - [test 4](|classes|FEDOF/examples/GetTotalDOF_test_4.F90)
! - [test 5](|classes|FEDOF/examples/GetTotalDOF_test_5.F90)
!
! See also: [[obj_GetTotalDOF1]], [[obj_GetTotalDOF2]]

INTERFACE
  MODULE FUNCTION obj_GetTotalDOF3(obj, globalElement, opt, &
                                   islocal) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    CHARACTER(*), INTENT(IN) :: opt
    !! which degrees of freedom: Vertex, Edge, Face, Cell or All.
    !! The first letter counts.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! number of degrees of freedom selected by `opt`
  END FUNCTION obj_GetTotalDOF3
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-19
! summary: Display the FEDOF
!
! Prints the state of the FEDOF. The output has these parts:
!
! 1. The message `msg` and the flag that tells if `obj` is ready to use.
! 2. The flags, counts, base continuity, base interpolation and largest
!    orders.
! 3. The information about the domain and the mesh.
! 4. Which order and offset arrays exist, and their sizes.
! 5. Each finite element.
!
! If the object is not initiated, the routine prints the first part and stops.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/Display_test_1.F90)
!
! See also: [[obj_DisplayCellOrder]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is the standard output
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                  DisplayCellOrder@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-19
! summary: Display the order of the cells
!
! Prints `msg`, then whether `cellOrder` exists. If it does, the routine
! also prints its size and its entries.
!
! Changes:
!   - 2026-12-21: Print `msg` first.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/Display_test_1.F90)
!
! See also: [[obj_Display]]

INTERFACE
  MODULE SUBROUTINE obj_DisplayCellOrder(obj, msg, unitno, full)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    CHARACTER(*), INTENT(IN) :: msg
    !! message to print first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is the standard output
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: full
    !! if true, print all entries of `cellOrder`
  END SUBROUTINE obj_DisplayCellOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetCellOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-22
! summary: Set the order of the cells
!
! Sets the order of every cell in `cellOrder`.
!
! - If `order` has one entry, all cells get that order.
! - Otherwise `order(ii)` is the order of element `ii`. The number `ii` is
!   a local element number if `islocal` is true. If not, it is a global
!   element number.
!
! Cells that `order` does not name get order zero.
!
! The routine also sets `maxCellOrder`. It gives `maxFaceOrder` and
! `maxEdgeOrder` the same value. That value is an upper bound of the face
! and edge orders of a conforming space.
!
! @note
! `Initiate` calls this routine. Call it yourself after the
! `cellOrder` array has its size `tCells`, and not before.
! @endnote
!
! See also: [[obj_SetFaceOrder]], [[obj_SetEdgeOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetCellOrder(obj, order, islocal)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! order of the cells. One entry sets all cells. Else `order(ii)` is
    !! the order of element `ii`, see `islocal`.
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `order(ii)` is the order of local element `ii`. If false,
    !! it is the order of global element `ii`. Default is false.
  END SUBROUTINE obj_SetCellOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetFaceOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-22
! summary: Set the order of the faces
!
! Sets the order of every face in `faceOrder`.
! The order of a face is the minimum order of the cells that share it.
!
! In a broken space, a face owns no DOFs. All face orders and
! `maxFaceOrder` are then zero.
!
! @note
! Call [[obj_SetCellOrder]] first. This routine reads `cellOrder`.
! @endnote
!
! Changes:
!   - 2026-11-02: in a broken space all face orders are zero
!
! See also: [[obj_SetCellOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetFaceOrder(obj)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
  END SUBROUTINE obj_SetFaceOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetEdgeOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-22
! summary: Set the order of the edges
!
! Sets the order of every edge in `edgeOrder`.
! The order of an edge is the minimum order of the cells around it.
!
! In a broken space, an edge owns no DOFs. All edge orders and
! `maxEdgeOrder` are then zero.
!
! @note
! Call [[obj_SetCellOrder]] first. This routine reads `cellOrder`.
! @endnote
!
! Changes:
!   - 2026-11-02: in a broken space all edge orders are zero
!
! See also: [[obj_SetCellOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetEdgeOrder(obj)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
  END SUBROUTINE obj_SetEdgeOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetFE@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-22
! summary: Configure the shared finite element for one mesh element
!
! Sets up the shared finite element for one mesh element.
! After the call, the finite element of that element topology holds the
! orders of the element.
!
! The routine does these steps:
!
! 1. Reads the cell, face and edge orders of the element.
! 2. Sets these orders in the finite element of the element topology.
! 3. Sets the orientations of the cell, faces and edges in the finite
!    element. A broken space skips this step, so the local numbering stays
!    local to the cell.
! 4. Sets the quadrature order to `scaleForQuadOrder` times the cell
!    order. The quadrature order is zero for a constant cell.
!
! In a broken space, the finite element uses the complete local basis at
! the cell order.
!
! @note
! All elements of one topology share one finite element. Use its shape
! data before you call `SetFE` for another element of that topology.
! @endnote
!
! Call `SetFE` before you evaluate the object that `GetFEPointer` returns.
!
! For hierarchical H1 triangles and quadrangles, pass cell and face orders
! as separate arrays, not as one scalar order. A face order stays the
! minimum of the neighbouring cell orders, even if the cell has a higher
! order. This path does not support variable-order Lagrange constraints.
!
! For uniform H1 triangles and quadrangles, the connectivity keeps the
! canonical global entity order. The basis evaluation applies the
! orientation.
!
! - Lagrange bases permute the edge-interior rows during the mapping to
!   the physical element.
! - Hierarchical bases apply modal orientation factors.
!
! @warning
! Do not reverse the connectivity as an extra orientation correction.
! @endwarning
!
! The geometry and the solution must use the same reference domain.
!
! Changes:
!   - 2026-10-30: Verify reversed-edge H1 traces through the shared FE.
!   - 2026-10-30: Preserve per-face orders for hierarchical H1 in 2D.
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/SetFE_test_1.F90)
!
! See also: [[obj_GetFEPointer]], [[obj_GetOrders]]

INTERFACE
  MODULE SUBROUTINE obj_SetFE(obj, globalElement, islocal)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_SetFE
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetMeshPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-23
! summary: Get a pointer to the mesh of the FEDOF
!
! Returns a pointer to the mesh that the FEDOF uses.
! This is the mesh of dimension `nsd` of the domain.
!
! @note
! The domain owns the mesh. Do not deallocate the mesh through this
! pointer.
! @endnote
!
! Returns:
!   ans : pointer to the mesh, `CLASS(AbstractMesh_)`
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetMeshPointer_test_1.F90)
!
! See also: [[obj_GetDomainPointer]]

INTERFACE
  MODULE FUNCTION obj_GetMeshPointer(obj) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    CLASS(AbstractMesh_), POINTER :: ans
    !! pointer to the mesh
  END FUNCTION obj_GetMeshPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetDomainPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-24
! summary: Get a pointer to the domain of the FEDOF
!
! Returns a pointer to the domain that the FEDOF uses.
! The pointer is the one that `Initiate` stored in `obj`.
!
! @note
! The caller owns the domain. Do not deallocate the domain through
! this pointer.
! @endnote
!
! Returns:
!   ans : pointer to the domain, `CLASS(AbstractDomain_)`
!
! See also: [[obj_GetMeshPointer]]

INTERFACE
  MODULE FUNCTION obj_GetDomainPointer(obj) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    CLASS(AbstractDomain_), POINTER :: ans
    !! pointer to the domain
  END FUNCTION obj_GetDomainPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetBaseInterpolation@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-24
! summary: Get the base interpolation
!
! Returns the name of the base interpolation of the FEDOF.
! The name has four letters in upper case, for example `"LAGR"` or
! `"HIER"`.
!
! Returns:
!   ans : `CHARACTER(:)`, allocatable, the base interpolation name
!
! See also: [[obj_GetCaseName]]

INTERFACE
  MODULE FUNCTION obj_GetBaseInterpolation(obj) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    CHARACTER(:), ALLOCATABLE :: ans
    !! base interpolation
  END FUNCTION obj_GetBaseInterpolation
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetCellOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-17
! summary: Get the order of the cell of an element
!
! Writes the order of the cell of an element into `ans(1)`.
! It sets `tsize` to 1.
!
! You can give a global element number or a local one. See `islocal`.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetCellOrder_test_1.F90)
!
! See also: [[obj_GetOrders]]

INTERFACE
  MODULE SUBROUTINE obj_GetCellOrder(obj, ans, tsize, globalElement, islocal)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! order of the cell; the size must be at least 1
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`; always 1
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetCellOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetFaceOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-17
! summary: Get the order of the faces of an element
!
! Writes the order of each face of an element into `ans`.
! Column `jj` of `ans` belongs to local face `jj` of the element.
! The three rows of a column hold the same order.
!
! In a broken space the stored face orders are zero, so the routine
! returns zeros. Use [[obj_GetOrders]] to get the cell order instead.
!
! You can give a global element number or a local one. See `islocal`.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetFaceOrder_test_1.F90)
!
! See also: [[obj_GetOrders]]

INTERFACE
  MODULE SUBROUTINE obj_GetFaceOrder(obj, ans, nrow, ncol, &
                                     globalElement, islocal)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(INOUT) :: ans(:, :)
    !! order of each face; `SIZE(ans, 1)` must be at least 3
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of rows written in `ans`; always 3
    !! `ncol` is the number of columns written in `ans`; it is the
    !! number of faces
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetFaceOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetEdgeOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-17
! summary: Get the order of the edges of an element
!
! Writes the order of each edge of an element into `ans`.
! Entry `jj` of `ans` belongs to local edge `jj` of the element.
! The routine sets `tsize` to the number of edges.
!
! In a broken space the stored edge orders are zero, so the routine
! returns zeros. Use [[obj_GetOrders]] to get the cell order instead.
!
! You can give a global element number or a local one. See `islocal`.
!
! See also: [[obj_GetOrders]]

INTERFACE
  MODULE SUBROUTINE obj_GetEdgeOrder(obj, ans, tsize, globalElement, islocal)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! order of each edge; the size must be at least the number of edges
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of edges written in `ans`
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetEdgeOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetOrders@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-24
! summary: Get element orders and orientations
!
! Returns the polynomial orders and the mesh orientations of one element.
! It gives them for the cell, the faces and the edges.
! `SetFE` uses this routine.
!
! The routine converts `globalElement` to a local element number once.
! It uses that local number for both the orders and the orientations.
!
! In a broken space, the local basis is complete. The routine then
! returns the cell order for every face and every edge. The stored face
! and edge orders stay zero, see [[obj_GetFaceOrder]].
!
! Changes:
!   - 2026-10-30: Use the converted local element for orientation lookup.
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!   - 2026-11-07: Return the cell order in broken spaces by `isBrokenSpace`.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetOrders_test_1.F90)
! - [test 2](|classes|FEDOF/examples/GetOrders_test_2.F90)
!
! See also: [[obj_SetFE]], [[obj_GetCellOrder]]

INTERFACE
  MODULE SUBROUTINE obj_GetOrders(obj, cellOrder, faceOrder, edgeOrder, &
                                  cellOrient, faceOrient, edgeOrient, &
                                  tCellOrder, tFaceOrder, tEdgeOrder, &
                                  tCellOrient, tFaceOrient, tEdgeOrient, &
                                  globalElement, islocal)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(INOUT) :: cellOrder(:)
    !! cell order in entries `1:tCellOrder`; the size must be at least 1
    INTEGER(I4B), INTENT(INOUT) :: faceOrder(:, :)
    !! face orders in `(1:3, 1:tFaceOrder)`; the three rows are equal
    INTEGER(I4B), INTENT(INOUT) :: edgeOrder(:)
    !! edge orders in entries `1:tEdgeOrder`
    INTEGER(I4B), INTENT(INOUT) :: cellOrient(:)
    !! cell orientations in entries `1:tCellOrient`
    INTEGER(I4B), INTENT(INOUT) :: faceOrient(:, :)
    !! face orientations in `(1:tFaceOrient(1), 1:tFaceOrient(2))`
    INTEGER(I4B), INTENT(INOUT) :: edgeOrient(:)
    !! edge orientations in entries `1:tEdgeOrient`
    INTEGER(I4B), INTENT(OUT) :: tCellOrder
    !! number of entries written in `cellOrder`; always 1
    INTEGER(I4B), INTENT(OUT) :: tFaceOrder
    !! number of faces written in `faceOrder`
    INTEGER(I4B), INTENT(OUT) :: tEdgeOrder
    !! number of entries written in `edgeOrder`
    INTEGER(I4B), INTENT(OUT) :: tCellOrient
    !! number of entries written in `cellOrient`
    INTEGER(I4B), INTENT(OUT) :: tFaceOrient(2)
    !! number of rows and columns written in `faceOrient`
    INTEGER(I4B), INTENT(OUT) :: tEdgeOrient
    !! number of entries written in `edgeOrient`
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
  END SUBROUTINE obj_GetOrders
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetMaxTotalConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-17
! summary: Get the largest number of degrees of freedom of an element
!
! Returns the largest number of degrees of freedom that one element has.
! This is the array size that `GetConnectivity_` needs for its `ans`.
!
! The routine checks every element, inactive ones too.
! It stores the result in `obj`. Later calls return the stored value.
! `Initiate` clears the stored value.
!
! Returns:
!   ans : `INTEGER(I4B)`, the largest number of DOFs of an element
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetMaxTotalConnectivity_test_1.F90)
! - [test 2](|classes|FEDOF/examples/GetMaxTotalConnectivity_test_2.F90)
! - [test 3](|classes|FEDOF/examples/GetMaxTotalConnectivity_test_3.F90)
! - [test 4](|classes|FEDOF/examples/GetMaxTotalConnectivity_test_4.F90)
!
! See also: [[obj_GetConnectivity_]]

INTERFACE
  MODULE FUNCTION obj_GetMaxTotalConnectivity(obj) RESULT(ans)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    INTEGER(I4B) :: ans
    !! largest number of degrees of freedom of an element
  END FUNCTION obj_GetMaxTotalConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetTotalQuadraturePoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Get the number of quadrature points of an element
!
! Returns the number of quadrature points that `SetFE` gives to an
! element. You do not have to call `SetFE` first. The routine does not
! make the quadrature points.
!
! The quadrature order is the cell order of the element, multiplied by
! `scaleForQuadOrder`.
!
! You can give a global element number or a local one. See `islocal`.
!
! @warning
! All elements of one topology share one finite element. This routine
! changes the quadrature order of that finite element. Call `SetFE` again
! before you use the finite element.
! @endwarning
!
! Returns:
!   ans : `INTEGER(I4B)`, the number of quadrature points
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetTotalQuadraturePoints_test_1.F90)
!
! See also: [[obj_GetTotalQuadraturePoints_]],
! [[obj_GetMaxTotalQuadraturePoints]], [[obj_GetQuadraturePointData_]],
! [[obj_SetFE]]

INTERFACE
  MODULE FUNCTION obj_GetTotalQuadraturePoints(obj, globalElement, &
                                               islocal) RESULT(ans)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    INTEGER(I4B) :: ans
    !! number of quadrature points of the element
  END FUNCTION obj_GetTotalQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetTotalQuadraturePoints_@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2027-01-01
! summary: Get the number of quadrature points of every element
!
! Returns the number of quadrature points of each element in `ans`. The
! index is the local element number. An inactive element gets 0.
!
! You do not have to call `SetFE` first. The routine does not make the
! quadrature points, and it does not allocate `ans`. Get the size of `ans`
! from `GetTotalElements` of the mesh.
!
! @warning
! All elements of one topology share one finite element. This routine
! changes the quadrature order of that finite element. Call `SetFE` again
! before you use the finite element.
! @endwarning
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetTotalQuadraturePoints__test_1.F90)
!
! See also: [[obj_GetTotalQuadraturePoints]],
! [[obj_GetQuadraturePointData_]], [[obj_SetFE]]

INTERFACE
  MODULE SUBROUTINE obj_GetTotalQuadraturePoints_(obj, ans, tsize)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! number of quadrature points of every element, by local number; the
    !! size must be at least `tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of elements of the mesh, active and inactive
  END SUBROUTINE obj_GetTotalQuadraturePoints_
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetMaxTotalQuadraturePoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-17
! summary: Get the largest number of quadrature points of an element
!
! Returns the largest number of quadrature points that one element needs.
!
! For each element, the routine does these steps.
!
! 1. It reads the cell order of the element.
! 2. It multiplies the order by `scaleForQuadOrder`. The result is the
!    quadrature order.
! 3. It sets this quadrature order on the finite element of the
!    topology. Then it counts the quadrature points.
!
! The routine returns the largest count. It checks every element,
! inactive ones too.
!
! The routine stores the result in `obj`. Later calls return the stored
! value. `Initiate` clears the stored value.
!
! @note
! All elements of one topology share one finite element. After this call,
! it keeps the quadrature order of the last element of that topology.
! Call `SetFE` before you use it.
! @endnote
!
! Changes:
!   - 2026-10-29: return the largest value, not the one of the last element
!
! Returns:
!   ans : `INTEGER(I4B)`, the largest number of quadrature points
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetMaxTotalQuadraturePoints_test_1.F90)
!
! See also: [[obj_GetTotalQuadraturePoints]], [[obj_SetFE]]

INTERFACE
  MODULE FUNCTION obj_GetMaxTotalQuadraturePoints(obj) RESULT(ans)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    INTEGER(I4B) :: ans
    !! largest number of quadrature points of an element
  END FUNCTION obj_GetMaxTotalQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetQuadraturePointData_@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Get the coordinates and weights of all quadrature points
!
! Returns the global coordinates of the quadrature points of all
! elements. It also returns their integration weights if you pass
! `weight`. The routine does not allocate the results.
!
! - `coord(:, ips, iel)` holds the coordinates of point `ips` of the
!   local element `iel`.
! - `nips(iel)` is the number of points of the element. It is zero for
!   an inactive element.
! - `weight(ips, iel)` is the quadrature weight times the Jacobian times
!   the thickness. The sum over the points of an element is its length,
!   area or volume.
!
! The columns `ips > nips(iel)` are zero. In 1D and 2D meshes the unused
! coordinates are zero too.
!
! Get the sizes from `GetMaxTotalQuadraturePoints` (`maxNips`) and
! `GetTotalElements` of the mesh (`nelem`).
!
!```fortran
! ALLOCATE (coord(3, maxNips, nelem), weight(maxNips, nelem), nips(nelem))
! CALL fedof%GetQuadraturePointData_(geofedof=geofedof, coord=coord, &
!                                    nips=nips, weight=weight)
!```
!
! @note
! The routine calls `SetFE` of `obj` and `geofedof` for each active
! element. Call `SetFE` again before you use their finite elements.
! @endnote
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetQuadraturePointData_test_1.F90)
!
! See also: [[obj_GetTotalQuadraturePoints]],
! [[obj_GetMaxTotalQuadraturePoints]], [[obj_SetFE]]

INTERFACE
  MODULE SUBROUTINE obj_GetQuadraturePointData_(obj, geofedof, coord, &
                                                nips, weight)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object that gives the quadrature points
    CLASS(FEDOF_), INTENT(INOUT) :: geofedof
    !! FEDOF object of the geometry, on the same mesh as `obj`
    REAL(DFP), INTENT(INOUT) :: coord(:, :, :)
    !! coordinates; the size must be at least `(3, maxNips, nelem)`
    INTEGER(I4B), INTENT(INOUT) :: nips(:)
    !! number of points of each element; the size must be at least `nelem`
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: weight(:, :)
    !! integration weights; the size must be at least `(maxNips, nelem)`
  END SUBROUTINE obj_GetQuadraturePointData_
END INTERFACE

!----------------------------------------------------------------------------
!                                             SetSparsity@SetSparsityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-09
! summary: Set the sparsity pattern of a matrix
!
! Sets the nonzero pattern of the matrix `mat` from the FEDOF.
! Two degrees of freedom (DOFs) are coupled when they share an element.
! For each active element, the routine couples all its DOFs with each
! other. It skips inactive elements.
!
! In a broken space, `isBrokenSpace` is true. The routine then also
! couples the DOFs of a cell with the DOFs of its active neighbour cells.
! A neighbour cell shares a facet with the cell. The numerical fluxes on
! the interior facets need these couplings.
!
! At the end, the routine finishes the pattern of `mat`.
! The generic `FEDOFSetSparsity` calls this routine for a single FEDOF.
!
! Changes:
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!   - 2026-11-03: Skip inactive elements; add neighbour-cell couplings for
!     broken spaces, controlled by `onlyCell`.
!   - 2026-11-11: Remove `onlyCell`; broken spaces always get the
!     neighbour-cell couplings.
!   - 2026-11-12: Broken spaces set the cell and neighbour-cell blocks in
!     one pass; the old code set the cell blocks twice.
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/SetSparsity_test_1.F90)
! - [test 2](|classes|FEDOF/examples/SetSparsity_test_2.F90)
!   with `FEDOFSetSparsity` for one FEDOF
! - [test 4](|classes|FEDOF/examples/SetSparsity_test_4.F90)
!   with a broken space
!
! See also: [[obj_SetSparsity2]], [[obj_SetSparsity3]], [[obj_SetSparsity4]]

INTERFACE FEDOFSetSparsity
  MODULE SUBROUTINE obj_SetSparsity1(obj, mat)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! sparse matrix; the routine sets and finishes its pattern
  END SUBROUTINE obj_SetSparsity1
END INTERFACE FEDOFSetSparsity

!----------------------------------------------------------------------------
!                                              SetSparsity@SetSparsityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-27
! summary: Set the sparsity pattern between two FEDOF
!
! Sets the nonzero pattern between the DOFs of two FEDOF that live on
! two different meshes. The rows come from `obj`. The columns come from
! `col_fedof`. The routine writes into the block `(ivar, jvar)` of `mat`.
!
! For each local element `iel` of `obj`, the routine does these steps.
!
! 1. It reads the matching element `cellToCell(iel)` of `col_fedof`.
! 2. It connects the DOFs of `iel` (rows) to the DOFs of that element
!    (columns).
!
! The routine skips the element `iel` in these cases.
!
! - `iel` is inactive in `obj`.
! - `cellToCell(iel)` is zero, so there is no matching element.
! - The matching element is inactive in `col_fedof`.
!
! If `obj` and `col_fedof` are both broken spaces, the routine adds more
! couplings. It connects the rows of `iel` to the matching cells of the
! active neighbours of `iel`. This is the same coupling as in
! [[obj_SetSparsity1]].
!
! @note
! This routine does not finish the pattern of `mat`. The caller must
! finish it.
! @endnote
!
! Changes:
!   - 2026-11-07: Skip inactive and unmatched elements.
!   - 2026-11-07: Add neighbour-cell couplings between two broken spaces.
!
! Examples
!
! - [test 6](|classes|FEDOF/examples/SetSparsity_test_6.F90)
!   through `FEDOFSetSparsity` for two meshes
!
! See also: [[obj_SetSparsity3]], [[obj_SetSparsity4]]

INTERFACE
  MODULE SUBROUTINE obj_SetSparsity2(obj, col_fedof, cellToCell, mat, &
                                     ivar, jvar)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    CLASS(FEDOF_), INTENT(INOUT) :: col_fedof
    !! FEDOF of the columns
    INTEGER(I4B), INTENT(IN) :: cellToCell(:)
    !! cell to cell map. `cellToCell(iel)` is the global element of
    !! `col_fedof` that matches the local element `iel` of `obj`.
    !! It is zero if no element matches.
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
  END SUBROUTINE obj_SetSparsity2
END INTERFACE

!----------------------------------------------------------------------------
!                                            SetSparsity@SetSparsityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-12
! summary: Set the sparsity pattern for a list of FEDOF
!
! Sets and finishes the nonzero pattern of `mat` from a list of FEDOF.
! Each FEDOF belongs to one physical variable.
!
! The routine handles the matrix in one of two ways.
!
! - If `mat` is a rectangle matrix, `fedofs(1)` gives the rows and
!   `fedofs(2)` gives the columns.
! - Otherwise, it sets the block `(ivar, jvar)` of `mat` for every pair of
!   FEDOF `fedofs(ivar)` and `fedofs(jvar)`.
!
! The routine skips a FEDOF that is not associated or has an empty mesh.
!
! For each pair, the routine picks the method from the meshes.
!
! - If both FEDOF use the same mesh, it calls [[obj_SetSparsity4]].
! - Otherwise, it builds the cell to cell map between the two meshes.
!   Then it calls [[obj_SetSparsity2]].
!
! Two broken spaces also get neighbour-cell couplings.
!
! @note
! All FEDOF must have the same `nsd`. The routine checks this only in
! debug builds.
! @endnote
!
! Changes:
!   - 2026-11-07: Add neighbour-cell couplings between two broken spaces.
!   - 2026-11-12: Two FEDOF on the same mesh use SetSparsity4; the cell to
!     cell map is not made for them.
!
! Examples
!
! - [test 2](|classes|FEDOF/examples/SetSparsity_test_2.F90)
!   with one FEDOF in the list
! - [test 5](|classes|FEDOF/examples/SetSparsity_test_5.F90)
!   with two FEDOF on the same mesh
! - [test 6](|classes|FEDOF/examples/SetSparsity_test_6.F90)
!   with two FEDOF on two meshes
!
! See also: [[obj_SetSparsity1]], [[obj_SetSparsity2]], [[obj_SetSparsity4]]

INTERFACE FEDOFSetSparsity
  MODULE SUBROUTINE obj_SetSparsity3(fedofs, mat)
    CLASS(FEDOFPointer_), INTENT(INOUT) :: fedofs(:)
    !! FEDOF of each physical variable
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! sparse matrix; the routine finishes its pattern
  END SUBROUTINE obj_SetSparsity3
END INTERFACE FEDOFSetSparsity

!----------------------------------------------------------------------------
!                                              SetSparsity@SetSparsityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-11
! summary: Set the sparsity pattern between two FEDOF on the same mesh
!
! Sets the nonzero pattern between the DOFs of two FEDOF on the same
! mesh. The rows come from `obj`. The columns come from `col_fedof`.
! The routine writes into the block `(ivar, jvar)` of `mat`.
! It is like [[obj_SetSparsity2]] with an identity cell to cell map.
!
! For each active element `iel`, the routine connects the DOFs of `iel`
! in `obj` (rows) to the DOFs of `iel` in `col_fedof` (columns).
! It skips inactive elements.
!
! If both are broken spaces, the routine also connects the rows of `iel`
! to the DOFs of its active neighbour cells, as in [[obj_SetSparsity1]].
!
! `obj` and `col_fedof` can be the same object.
!
! @note
! `obj` and `col_fedof` must use the same mesh. The routine checks this
! only in debug builds.
! @endnote
!
! @note
! This routine does not finish the pattern of `mat`. The caller must
! finish it.
! @endnote
!
! Examples
!
! - [test 5](|classes|FEDOF/examples/SetSparsity_test_5.F90)
!
! See also: [[obj_SetSparsity2]], [[obj_SetSparsity3]]

INTERFACE
  MODULE SUBROUTINE obj_SetSparsity4(obj, col_fedof, mat, ivar, jvar)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    CLASS(FEDOF_), INTENT(INOUT) :: col_fedof
    !! FEDOF of the columns
    TYPE(CSRMatrix_), INTENT(INOUT) :: mat
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
  END SUBROUTINE obj_SetSparsity4
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetFEPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-21
! summary: Get the finite element of an element
!
! Returns a pointer to the finite element of an element.
! The FEDOF holds one finite element for each element topology. Elements of
! the same topology share the same finite element.
!
! The finite element keeps the orders and orientations of the last element
! for which you called [[obj_SetFE]]. Call it for your element first.
!
! In a broken space, the finite element is the broken variant that the
! interpolation needs. The broken property comes from the numbering of
! the DOFs inside the cell. The local polynomial does not change. A broken
! space does not reduce the order of shared faces. It does not correct the
! orientation of shared edges.
!
! Changes:
!   - 2026-10-30: Support cell-owned DG numbering and local evaluation.
!
! Returns:
!   ans : `CLASS(AbstractFE_)`, pointer - the finite element
!
! See also: [[obj_SetFE]]

INTERFACE
  MODULE FUNCTION obj_GetFEPointer(obj, globalElement, islocal) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: islocal
    !! if true, `globalElement` is a local element number; default is false
    CLASS(AbstractFE_), POINTER :: ans
    !! pointer to the finite element
  END FUNCTION obj_GetFEPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetSumElemTotalDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-27
! summary: Sum of the total DOFs of all active elements
!
! Returns the sum of the number of degrees of freedom (DOFs) of all
! active elements.
!
! A DOF shared by several elements counts once for each element. The sum
! is therefore the size of a fully discontinuous vector.
!
! The routine stores the sum in `obj` at the first call. Later calls
! return the stored value. `Initiate` and `DEALLOCATE` clear it.
!
! Returns:
!   ans : `INTEGER(I4B)` - sum of the element DOFs
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetSumElemTotalDOF_test_1.F90)
!
! See also: [[obj_GetTotalDOF2]], [[obj_GetMaxTotalConnectivity]]

INTERFACE
  MODULE FUNCTION obj_GetSumElemTotalDOF(obj) RESULT(ans)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object; it stores the sum at the first call
    INTEGER(I4B) :: ans
    !! sum of the total DOFs of all active elements
  END FUNCTION obj_GetSumElemTotalDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetTotalActiveCells@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-28
! summary: Get the total number of active cells
!
! Returns the number of active cells of the mesh of the FEDOF.
!
! The routine counts the active cells at the first call and stores the
! count in `obj`. Later calls return the stored count. `Initiate` and
! `DEALLOCATE` clear it.
!
! Returns:
!   ans : `INTEGER(I4B)` - total number of active cells
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetTotalActiveCells_test_1.F90)
! - [test 2](|classes|FEDOF/examples/GetTotalActiveCells_test_2.F90)
!
! See also: [[obj_GetTotalCells]]

INTERFACE
  MODULE FUNCTION obj_GetTotalActiveCells(obj) RESULT(ans)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object; it stores the count at the first call
    INTEGER(I4B) :: ans
    !! total number of active cells
  END FUNCTION obj_GetTotalActiveCells
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetIsBrokenSpace@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Return true if the space is broken
!
! Returns true if the FEDOF is a broken space.
! In a broken space, each cell owns its DOFs. Cells do not share DOFs.
!
! Returns:
!   ans : `LOGICAL(LGT)` - true if the space is broken
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetIsBrokenSpace_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetIsBrokenSpace(obj) RESULT(ans)
    CLASS(FEDOF_), INTENT(IN) :: obj
    !! FEDOF object
    LOGICAL(LGT) :: ans
    !! true if the space is broken
  END FUNCTION obj_GetIsBrokenSpace
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-08
! summary: Initiate the FEDOF from a toml table
!
! Initiates `obj` from the toml table `table` and the domain `dom`.
! The FEDOF uses the mesh of dimension `nsd` of `dom`.
!
! The routine reads these keys from the table.
!
! - `order` gives the order of the cells. It is a number, a list, or the
!   name of a csv file with the element number and the order of each
!   element (see `ImportFromToml_test_2`).
! - `islocal` tells if the element numbers in `order` are local.
!   The default is false.
! - `scaleForQuadOrder` is the factor that gives the quadrature order
!   from the cell order. The default is 2.
!
! If `order` is absent, each cell gets the order of its geometry.
!
! The finite element of each topology reads its own keys from the same
! table. These include `baseContinuity`, `baseInterpolation`,
! `brokenSpace`, `ipType` and the quadrature options. The FEDOF takes its
! base continuity, base interpolation and `isBrokenSpace` from them.
! The key `brokenSpace` is false by default.
!
! Changes:
!   - 2026-11-02: `isBrokenSpace` comes from the finite elements.
!
! See also: [[obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, dom)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the FEDOF
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! domain; the FEDOF uses its mesh of dimension nsd
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-08
! summary: Initiate the FEDOF from a toml file
!
! Initiates `obj` from a table of a toml file.
!
! 1. The routine reads the toml file. You give it either as the name
!    `filename` or as the opened file `afile`.
! 2. It finds the table `tomlName` in the file.
! 3. It initiates `obj` from that table, as [[obj_ImportFromToml1]] does.
!
! @note
! The routine reports a missing table only in debug builds.
! @endnote
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/ImportFromToml_test_1.F90)
! - [test 2](|classes|FEDOF/examples/ImportFromToml_test_2.F90)
! - [test 3](|classes|FEDOF/examples/ImportFromToml_test_3.F90)
! - [test 4](|classes|FEDOF/examples/ImportFromToml_test_4.F90)
! - [test 5](|classes|FEDOF/examples/ImportFromToml_test_5.F90)
! - [test 6](|classes|FEDOF/examples/ImportFromToml_test_6.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, dom, afile, &
                                        filename, printToml)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table in the file
    CLASS(AbstractDomain_), TARGET, INTENT(IN) :: dom
    !! domain; the FEDOF uses its mesh of dimension nsd
    TYPE(TxtFile_), INTENT(INOUT), OPTIONAL :: afile
    !! toml file, already opened; use it instead of `filename`
    CHARACTER(*), INTENT(IN), OPTIONAL :: filename
    !! name of the toml file; use it instead of `afile`
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: printToml
    !! not used by this routine
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetCellFEWorkData_@WorkDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Fill CellFEWorkData_ of one cell
!
! Fills `work` with the geometry and interpolation data of one cell. Call
! it on the FEDOF of the solution. Call `Initiate` of
! `CellFEWorkData_Method` on `work` once before the first call.
!
! The routine sets, in this order:
!
! 1. `localCell`, `globalCell` and `elemTopo` from the mesh,
! 2. `order(1:order_tsize)` with `GetCellOrder`,
! 3. `feptr` and `geofeptr`, the finite elements of the cell in `obj`
!    and `geofedof`,
! 4. `fecon` and `geofecon` with `GetConnectivity_` and `opt="A"`,
! 5. `xij` with the node coordinates of the cell,
! 6. `quad`, `elemsd` and `geoElemsd` with `GetGlobalElemShapeData2` of
!    `feptr`, at the quadrature points of the cell.
!
! @note
! The caller owns `feptr` and `geofeptr`. On exit they point to the
! finite elements of the cell, which `obj` and `geofedof` share between
! the cells of one topology. They stay valid until the next call to
! `SetFE` on the same FEDOF.
! @endnote
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetCellFEWorkData__test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetCellFEWorkData_(obj, geofedof, work, feptr, &
                                           geofeptr, globalElement, islocal)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF of the solution
    CLASS(FEDOF_), INTENT(INOUT) :: geofedof
    !! FEDOF of the geometry
    TYPE(CellFEWorkData_), INTENT(INOUT) :: work
    !! cell work data, initiated by `Initiate` before the first call
    CLASS(AbstractFE_), POINTER, INTENT(INOUT) :: feptr
    !! on exit, the finite element of the solution on the cell
    CLASS(AbstractFE_), POINTER, INTENT(INOUT) :: geofeptr
    !! on exit, the finite element of the geometry on the cell
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number; default false
  END SUBROUTINE obj_GetCellFEWorkData_
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetFaceFEWorkData_@WorkDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Fill FaceFEWorkData_ of one face of a cell
!
! Fills `work` with the geometry and interpolation data of the face
! `localFaceNumber` of one cell. Call it on the FEDOF of the solution.
! Call `Initiate` of `FaceFEWorkData_Method` on `work` once before the
! first call.
!
! The routine sets, in this order:
!
! 1. the parent data as in `GetCellFEWorkData_`, except `quad`, `elemsd`
!    and `geoElemsd`,
! 2. `localFace` and `cellMeasure` from the arguments,
! 3. `faceOrient(1:faceOrient_tsize)` with `GetFaceOrientation` of the
!    mesh,
! 4. `quad`, `facetQuad`, `elemsd`, `facetElemsd`, `geoElemsd` and
!    `geoFacetElemsd` with `GetGlobalFacetElemShapeData2` of `feptr`, at
!    the quadrature points of the face,
! 5. `faceMeasure`, the sum of the effective weights of `facetElemsd`.
!
! @note
! `elemsd` and `geoElemsd` hold the cell shape functions at the
! quadrature points of the face, so they cannot give the cell measure.
! The caller supplies `cellMeasure`, cached or computed with
! `GetCellFEWorkData_`.
! @endnote
!
! @note
! The caller owns `feptr` and `geofeptr`, as in `GetCellFEWorkData_`.
! @endnote
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetFaceFEWorkData__test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetFaceFEWorkData_( &
    obj, geofedof, work, feptr, geofeptr, globalElement, localFaceNumber, &
    cellMeasure, islocal)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF of the solution
    CLASS(FEDOF_), INTENT(INOUT) :: geofedof
    !! FEDOF of the geometry
    TYPE(FaceFEWorkData_), INTENT(INOUT) :: work
    !! face work data, initiated by `Initiate` before the first call
    CLASS(AbstractFE_), POINTER, INTENT(INOUT) :: feptr
    !! on exit, the finite element of the solution on the cell
    CLASS(AbstractFE_), POINTER, INTENT(INOUT) :: geofeptr
    !! on exit, the finite element of the geometry on the cell
    INTEGER(I4B), INTENT(IN) :: globalElement
    !! global element number, or local element number if `islocal` is true
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local number of the face in the cell
    REAL(DFP), INTENT(IN) :: cellMeasure
    !! area (2D) or volume (3D) of the cell
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: islocal
    !! if true, `globalElement` is a local element number; default false
  END SUBROUTINE obj_GetFaceFEWorkData_
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetJumpFEWorkData_@WorkDataMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Fill JumpFEWorkData_ of one internal facet element
!
! Fills `work` with the data of the face $\Gamma_e$ of an internal facet
! element, seen from its master and slave cells. Call it on the FEDOF of
! the solution. Call `Initiate` of `JumpFEWorkData_Method` on `work` once
! before the first call.
!
! The master defines the quadrature points of $\Gamma_e$. Point `q` of
! the slave is the same physical point as point `q` of the master, and
! has the same weight. The routine sets, in this order:
!
! 1. `facetElement`,
! 2. `master` with `GetFaceFEWorkData_`,
! 3. the parent data of `slave`, its `localFace`, `cellMeasure` and
!    `faceOrient`. `slave%faceMeasure` is `master%faceMeasure`.
! 4. `slave%quad`, the points of the master in the reference coordinates
!    of the slave cell:
!    - `slavePointMethod` 1: `GetInterpolation_` gives the physical
!      points of the master, and `GetLocalCoordFromGlobalCoord` inverts
!      the geometry map of the slave cell,
!    - `slavePointMethod` 2: `GetSlaveFacetQuadraturePoints` uses the
!      face orientation codes of both cells,
! 5. `slave%elemsd` and `slave%geoElemsd` at `slave%quad`,
! 6. `fecon(1:fecon_tsize)`, the connectivity of the master followed by
!    that of the slave.
!
! `facetQuad`, `facetElemsd` and `geoFacetElemsd` of `slave` are not set.
! The weights, the Jacobian and the normal of $\Gamma_e$ come from
! `master%facetElemsd`.
!
! @note
! The caller owns `feptr` and `geofeptr`. On exit they point to the
! finite elements of the slave cell. The caller checks that the facet
! element is internal, and supplies the cell measures.
! @endnote
!
! Examples
!
! - [test 1](|classes|FEDOF/examples/GetJumpFEWorkData__test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetJumpFEWorkData_(obj, geofedof, work, feptr, &
                                           geofeptr, facetElement, &
                                           masterCellMeasure, &
                                           slaveCellMeasure, x, xi)
    CLASS(FEDOF_), INTENT(INOUT) :: obj
    !! FEDOF of the solution
    CLASS(FEDOF_), INTENT(INOUT) :: geofedof
    !! FEDOF of the geometry
    TYPE(JumpFEWorkData_), INTENT(INOUT) :: work
    !! jump work data, initiated by `Initiate` before the first call
    CLASS(AbstractFE_), POINTER, INTENT(INOUT) :: feptr
    !! on exit, the finite element of the solution on the slave cell
    CLASS(AbstractFE_), POINTER, INTENT(INOUT) :: geofeptr
    !! on exit, the finite element of the geometry on the slave cell
    INTEGER(I4B), INTENT(IN) :: facetElement
    !! number of an internal facet element of the mesh
    REAL(DFP), INTENT(IN) :: masterCellMeasure
    !! area (2D) or volume (3D) of the master cell
    REAL(DFP), INTENT(IN) :: slaveCellMeasure
    !! area (2D) or volume (3D) of the slave cell
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: x(:, :)
    !! work array of size (3, nips), nips the number of face points.
    !! Needed only when `work%slavePointMethod` is 1.
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: xi(:, :)
    !! work array of size (4, nips).
    !! Needed only when `work%slavePointMethod` is 1.
  END SUBROUTINE obj_GetJumpFEWorkData_
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE FEDOF_Class
