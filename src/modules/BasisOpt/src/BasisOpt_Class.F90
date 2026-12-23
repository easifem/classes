! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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
! date: 2026-10-29
! summary: Basis configuration, quadrature and H1 shape-function operations
!
! Defines `BasisOpt_` and the immutable `TypeBasisOpt` default value. Public
! bindings configure and evaluate line, triangle and quadrangle bases.
!
MODULE BasisOpt_Class
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: eleminfo => TypeRefelemOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE

! INTEGER(I4B), PARAMETER :: FE_DOF_POINT_EVAL = 1_I4B
! INTEGER(I4B), PARAMETER :: FE_TRANSFORM_IDENTITY = 1_I4B
! INTEGER(I4B), PARAMETER :: DEFAULT_TRANSFORM_TYPE = 1_I4B
#define _DEFAULT_DOF_TYPE_ [1, 1, 1, 1]

PUBLIC :: BasisOpt_
PUBLIC :: TypeBasisOpt

!----------------------------------------------------------------------------
!                                                             BasisOpt_Class
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-09
! summary: Configuration and workspaces for multidimensional basis functions
!
! `BasisOpt_` holds the settings of a multidimensional basis.
! It also holds the quadrature options and reusable work arrays.
!
! The settings are:
!
! - element and topology data;
! - polynomial orders and orientations;
! - polynomial parameters and reference coordinates.
!
! The defaults come from [[TypeBasisOpt]]. They describe an object that is
! not initiated, with zero dimensions and zero DOFs. The basis is scalar H1
! Lagrange, with equidistant points and a Monomial polynomial basis.
! The Jacobi parameters `alpha` and `beta` are 0 and `lambda` is 0.5.
!
! Layout of the array components:
!
! - Directional data has three entries, one for each direction.
! - Face arrays have three rows and one column for each face.
! - Edge arrays have one entry for each edge.
! - `refelemCoord` has shape (3, 8), one column for each vertex.
!
! The order and orientation of an entity type share one active size
! counter, for example `tFaceOrder` for faces.
!
! @note
! Call `Initiate` to set the topology and quadrature data consistently.
! The low-level setters do not recompute the derived values.
! @endnote
!
! The shape-function methods can resize the work arrays.
! Call `DEALLOCATE` to restore the defaults and release the work arrays.
!
! The local cell routines of the Lagrange basis compute the polynomial
! coefficients in the first call and reuse them in the next calls. The
! setters make the next call compute them again if they change the order,
! or another option on which the coefficients depend.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Initiate_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Initiate_test_2.F90)
!
! See also: [[obj_Initiate]], [[obj_SetOrder]], [[obj_Deallocate]]

TYPE :: BasisOpt_
  PRIVATE
  LOGICAL(LGT) :: firstCall = math%yes
  !! True if the next Lagrange cell evaluation must compute `coeff`.
  LOGICAL(LGT) :: isInit = math%no
  !! True after `Initiate` has run.
  LOGICAL(LGT) :: isIsotropicOrder = math%no
  !! True if the isotropic order `order` is set.
  LOGICAL(LGT) :: isAnisotropicOrder = math%no
  !! True if the directional orders `anisoOrder` are set.
  LOGICAL(LGT) :: isIpType = math%no
  !! True if the caller gave an interpolation point type.
  LOGICAL(LGT) :: isEdgeOrder = math%no
  !! True if the edge orders are set.
  LOGICAL(LGT) :: isFaceOrder = math%no
  !! True if the face orders are set.
  LOGICAL(LGT) :: isCellOrder = math%no
  !! True if the cell orders are set.
  LOGICAL(LGT) :: isCellOrient = math%no
  !! True if the cell orientation is set.
  LOGICAL(LGT) :: isFaceOrient = math%no
  !! True if the face orientation is set.
  LOGICAL(LGT) :: isEdgeOrient = math%no
  !! True if the edge orientation is set.
  LOGICAL(LGT) :: isBrokenSpace = math%no
  !! True for a broken space.
  INTEGER(I4B) :: tdof = math%zero_i
  !! Total number of degrees of freedom.
  INTEGER(I4B) :: nsd = math%zero_i
  !! Number of spatial dimensions.
  INTEGER(I4B) :: xidim = math%zero_i
  !! Dimension of the reference element, not its codimension.
  INTEGER(I4B) :: topoType = math%zero_i
  !! Topology code of the element: point, line, triangle, quadrangle,
  !! tetrahedron, hexahedron, prism or pyramid.
  INTEGER(I4B) :: elemType = math%zero_i
  !! Element type code.
  INTEGER(I4B) :: elemIndx = math%zero_i
  !! Index of `topoType` in the list of topologies.
  INTEGER(I4B) :: feType = fevaropt%Scalar
  !! Finite element value type code: scalar, vector or matrix.
  INTEGER(I4B) :: tEdgeOrder = math%zero_i
  !! Active size of `edgeOrder` and `edgeOrient`.
  INTEGER(I4B) :: tFaceOrder = math%zero_i
  !! Active number of columns of `faceOrder` and `faceOrient`.
  INTEGER(I4B) :: tCellOrder = math%zero_i
  !! Active size of `cellOrder` and `cellOrient`.
  INTEGER(I4B) :: transformType = math%zero_i
  !! Transformation type of the polynomial space.
  !! It is not used yet. `Initiate` leaves it at zero.
  INTEGER(I4B) :: ipType = ipopt%Equidistance
  !! Interpolation point type, used to build Lagrange points.
  INTEGER(I4B) :: order = math%zero_i
  !! Isotropic order of the basis function.
  INTEGER(I4B) :: anisoOrder(3) = math%zero_i
  !! Anisotropic order of the basis function in the x, y and z directions.
  INTEGER(I4B) :: edgeOrder(eleminfo%maxEdges) = math%zero_i
  !! Order on each edge of the element.
  INTEGER(I4B) :: edgeOrient(eleminfo%maxEdges) = math%one_i
  !! Orientation of each edge of the element.
  INTEGER(I4B) :: faceOrder(3, eleminfo%maxFaces) = math%zero_i
  !! Order of approximation on each face of the element.
  INTEGER(I4B) :: faceOrient(3, eleminfo%maxFaces) = math%one_i
  !! Orientation of each face.
  INTEGER(I4B) :: cellOrder(3) = math%zero_i
  !! Order of approximation inside the element.
  INTEGER(I4B) :: cellOrient(3) = math%one_i
  !! Orientation of the cell.
  INTEGER(I4B) :: dofType(4) = _DEFAULT_DOF_TYPE_
  !! DOF type of the shape functions. It is stored, but not used yet.
  !! Entry 1 is for vertices, 2 for edges, 3 for faces and 4 for the cell.
  INTEGER(I4B) :: basisType(3) = polyopt%Monomial
  !! Polynomial basis code in the x, y and z directions.
  !! Examples are Monomial, Jacobi, Legendre, Chebyshev, Lobatto and
  !! Ultraspherical.
  REAL(DFP) :: alpha(3) = math%zero
  !! Jacobi parameter alpha in each direction.
  REAL(DFP) :: beta(3) = math%zero
  !! Jacobi parameter beta in each direction.
  REAL(DFP) :: lambda(3) = math%half
  !! Ultraspherical parameter in each direction.
  CHARACTER(1) :: refelemDomain = "B"
  !! Reference domain code, used for coordinates, basis and quadrature.
  !! It is "U" for the unit domain or "B" for the biunit domain.
  CHARACTER(2) :: baseContinuity = "H1"
  !! Continuity code: "H1", "HC" (HCurl), "HD" (HDiv) or "DG".
  !! `Initiate` sets it from the first two characters, in uppercase.
  CHARACTER(4) :: baseInterpolation = "LAGR"
  !! Interpolation family code. `Initiate` sets it from the first four
  !! characters, in uppercase.
  !! The families are Lagrange, Hierarchy, Orthogonal, Hermit and
  !! Serendipity.
  REAL(DFP) :: refelemCoord(3, 8) = math%zero
  !! Reference vertex coordinates. The active columns depend on the
  !! topology.
  CHARACTER(128) :: basisType_char(3) = "MONOMIAL"
  !! Name of the polynomial basis in each direction.
  CHARACTER(128) :: ipType_char = "EQUIDISTANCE"
  !! Name of the interpolation point type.
  CHARACTER(6) :: feType_char = "SCALAR"
  !! Name of the finite element type: scalar, vector or matrix.
  TYPE(QuadratureOpt_) :: quadOpt
  !! Quadrature options.
  REAL(DFP), ALLOCATABLE :: coeff(:, :), xx(:, :)
  !! Work arrays of the Lagrange interpolation.
  !! `coeff` holds the polynomial coefficients of the cell. It is reused
  !! while `firstCall` is false.
  !! `xx` holds the evaluation of the basis points.
  REAL(DFP), ALLOCATABLE :: facetCoeff(:, :)
  !! Polynomial coefficients of the facet. The facet routines compute them
  !! in each call.
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  !! Interpolation points of the Lagrange interpolation.
  REAL(DFP), ALLOCATABLE :: temp(:, :, :)
  !! Scratch array of the local shape-function evaluation.

CONTAINS

  !@ConstructorMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: DEALLOCATE => &
    obj_Deallocate
  !! Restore the default settings and release the work arrays.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate the basis and quadrature options.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Copy => obj_Copy
  !! Copy the basis options and the allocated work arrays.
  GENERIC, PUBLIC :: ASSIGNMENT(=) => Copy
  !! Assignment `obj1 = obj2` copies `obj2` into `obj1`.

  !@IOMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the settings and the allocation state of the work arrays.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: MdEncode => obj_MdEncode
  !! Encode selected basis options as a Markdown table.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: ReactEncode => &
    obj_ReactEncode
  !! Encode selected basis options as a React table.
  PROCEDURE, NON_OVERRIDABLE, PRIVATE, PASS(obj) :: ImportFromToml1 => &
    obj_ImportFromToml1
  !! Import basis and quadrature configuration from a TOML table.
  PROCEDURE, NON_OVERRIDABLE, PRIVATE, PASS(obj) :: ImportFromToml2 => &
    obj_ImportFromToml2
  !! Import a named basis table from a TOML document.
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Import from toml file

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Assign selected stored configuration values.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Select approximation orders and compute the DOF count.
  PROCEDURE, PUBLIC, PASS(obj) :: SetCellOrder => obj_SetCellOrder
  !! Set cell order data and activity state.
  PROCEDURE, PUBLIC, PASS(obj) :: SetFaceOrder => obj_SetFaceOrder
  !! Set face order data and activity state.
  PROCEDURE, PUBLIC, PASS(obj) :: SetEdgeOrder => obj_SetEdgeOrder
  !! Set edge order data and activity state.
  PROCEDURE, PUBLIC, PASS(obj) :: SetIsotropicOrder => obj_SetIsotropicOrder
  !! Set isotropic degree and recompute Lagrange DOFs.
  PROCEDURE, PUBLIC, PASS(obj) :: SetAnisotropicOrder => &
    obj_SetAnisotropicOrder
  !! Set directional degrees and recompute Lagrange DOFs.
  PROCEDURE, PRIVATE, PASS(obj) :: ResetAnisotropicOrder => &
    obj_ResetAnisotropicOrder
  !! Restore default directional degrees and activity flag.
  PROCEDURE, PRIVATE, PASS(obj) :: ResetIsotropicOrder => &
    obj_ResetIsotropicOrder
  !! Restore default isotropic degree and activity flag.
  PROCEDURE, PUBLIC, PASS(obj) :: SetTotalDOF => obj_SetTotalDOF
  !! Assign the stored DOF count.
  PROCEDURE, PUBLIC, PASS(obj) :: Line_SetQuadratureOrder
  !! Set Quadrature Order for a line.
  PROCEDURE, PUBLIC, PASS(obj) :: Triangle_SetQuadratureOrder
  !! Set Quadrature Order for a triangle.
  PROCEDURE, PUBLIC, PASS(obj) :: Quadrangle_SetQuadratureOrder
  !! Set Quadrature Order for a quadrangle.
  PROCEDURE, PUBLIC, PASS(obj) :: Tetrahedron_SetQuadratureOrder
  !! Set Quadrature Order for a tetrahedron.
  PROCEDURE, PUBLIC, PASS(obj) :: Hexahedron_SetQuadratureOrder
  !! Set Quadrature Order for a hexahedron.
  PROCEDURE, PUBLIC, PASS(obj) :: Line_SetQuadratureType
  !! Set Quadrature Type for a line.
  PROCEDURE, PUBLIC, PASS(obj) :: Triangle_SetQuadratureType
  !! Set Quadrature Type for a triangle.
  PROCEDURE, PUBLIC, PASS(obj) :: Quadrangle_SetQuadratureType
  !! Set Quadrature Type for a quadrangle.
  PROCEDURE, PUBLIC, PASS(obj) :: Tetrahedron_SetQuadratureType
  !! Set Quadrature Type for a tetrahedron.
  PROCEDURE, PUBLIC, PASS(obj) :: Hexahedron_SetQuadratureType
  !! Set Quadrature Type for a hexahedron.
  PROCEDURE, PUBLIC, PASS(obj) :: SetCellOrientation => obj_SetCellOrientation
  !! Set cell orientation data and activity state.
  !! It does nothing when `isBrokenSpace` is true.
  PROCEDURE, PUBLIC, PASS(obj) :: SetFaceOrientation => &
    obj_SetFaceOrientation
  !! Set face orientation data and activity state.
  !! It does nothing when `isBrokenSpace` is true.
  PROCEDURE, PUBLIC, PASS(obj) :: SetEdgeOrientation => &
    obj_SetEdgeOrientation
  !! Set edge orientation data and activity state.
  !! It does nothing when `isBrokenSpace` is true.
  PROCEDURE, PUBLIC, PASS(obj) :: Line_FixOrientOfNptrs
  !! Orient line connectivity.
  !! It does nothing when `isBrokenSpace` is true.
  PROCEDURE, PUBLIC, PASS(obj) :: Quadrangle_FixOrientOfNptrs
  !! Orient quadrangle connectivity.
  !! It does nothing when `isBrokenSpace` is true.
  PROCEDURE, PUBLIC, PASS(obj) :: Triangle_FixOrientOfNptrs
  !! Orient triangle connectivity.
  !! It does nothing when `isBrokenSpace` is true.
  PROCEDURE, PUBLIC, PASS(obj) :: Tetrahedron_FixOrientOfNptrs
  !! Orient tetrahedron connectivity.
  !! It does nothing when `isBrokenSpace` is true.
  PROCEDURE, PUBLIC, PASS(obj) :: Hexahedron_FixOrientOfNptrs
  !! Orient hexahedron connectivity.
  !! It does nothing when `isBrokenSpace` is true.

  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalFace => obj_GetTotalFace
  !! Return the number of reference facets.
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalVertex => obj_GetTotalVertex
  !! Return the number of reference vertices.
  PROCEDURE, PUBLIC, PASS(obj) :: GetNSD => obj_GetNSD
  !! Return the physical spatial dimension.
  PROCEDURE, PUBLIC, PASS(obj) :: GetRefElemCoord => obj_GetRefElemCoord
  !! Copy reference vertex coordinates.
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalDOF => obj_GetTotalDOF
  !! Return the stored basis DOF count.
  PROCEDURE, PUBLIC, PASS(obj) :: GetTopologyType => &
    obj_GetTopologyType
  !! Return the reference topology code.
  PROCEDURE, PUBLIC, PASS(obj) :: GetParam => obj_GetParam
  !! Read selected stored configuration values.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetTotalQuadraturePoints => obj_GetTotalQuadraturePoints
  !! Return the configured cell quadrature point count.
  PROCEDURE, PUBLIC, PASS(obj) :: GetBaseInterpolation => &
    obj_GetBaseInterpolation
  !! Return the four-character basis family code.
  PROCEDURE, PUBLIC, PASS(obj) :: GetBaseContinuity => &
    obj_GetBaseContinuity
  !! Return the two-character continuity code.
  PROCEDURE, PUBLIC, PASS(obj) :: GetIpType => obj_GetIpType
  !! Return the interpolation point type code.
  PROCEDURE, PUBLIC, PASS(obj) :: GetCellOrder => obj_GetCellOrder
  !! Copy active cell polynomial orders.
  PROCEDURE, PUBLIC, PASS(obj) :: GetFaceOrder => obj_GetFaceOrder
  !! Copy active face polynomial orders.
  PROCEDURE, PUBLIC, PASS(obj) :: GetEdgeOrder => obj_GetEdgeOrder
  !! Copy active edge polynomial orders.
  PROCEDURE, PUBLIC, PASS(obj) :: GetIsBrokenSpace => obj_GetIsBrokenSpace
  !! Return whether the space is broken.
  PROCEDURE, PUBLIC, PASS(obj) :: Line_GetQuadraturePoints
  !! Get Quadrature Points for a line.
  PROCEDURE, PUBLIC, PASS(obj) :: Triangle_GetQuadraturePoints
  !! Get Quadrature Points for a triangle.
  PROCEDURE, PUBLIC, PASS(obj) :: Quadrangle_GetQuadraturePoints
  !! Get Quadrature Points for a quadrangle.
  PROCEDURE, PUBLIC, PASS(obj) :: Tetrahedron_GetQuadraturePoints
  !! Get Quadrature Points for a tetrahedron.
  PROCEDURE, PUBLIC, PASS(obj) :: Hexahedron_GetQuadraturePoints
  !! Get Quadrature Points for a hexahedron.
  PROCEDURE, PUBLIC, PASS(obj) :: Line_GetFacetQuadraturePoints
  !! Get Facet Quadrature Points for a line. Not implemented yet.
  PROCEDURE, PUBLIC, PASS(obj) :: Triangle_GetFacetQuadraturePoints
  !! Get Facet Quadrature Points for a triangle.
  PROCEDURE, PUBLIC, PASS(obj) :: Quadrangle_GetFacetQuadraturePoints
  !! Get Facet Quadrature Points for a quadrangle.
  PROCEDURE, PUBLIC, PASS(obj) :: Tetrahedron_GetFacetQuadraturePoints
  !! Get Facet Quadrature Points for a tetrahedron.
  PROCEDURE, PUBLIC, PASS(obj) :: Hexahedron_GetFacetQuadraturePoints
  !! Get Facet Quadrature Points for a hexahedron.

  !@ LineH1LagrangeFEMethods
  PROCEDURE, PUBLIC, PASS(obj) :: LineH1LagFE_GetLocalElemShapeData
  !! Evaluate local cell shapes for Line H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: LineH1LagFE_GetLocalFacetElemShapeData
  !! Evaluate local facet shapes for Line H1 Lagrange. Not implemented yet.
  PROCEDURE, PUBLIC, PASS(obj) :: LineH1LagFE_GetGlobalElemShapeData
  !! Map cell shapes to physical coordinates for Line H1 Lagrange.

  !@ LineH1HierarchicalFEMethods
  PROCEDURE, PUBLIC, PASS(obj) :: LineH1HieFE_GetLocalElemShapeData
  !! Evaluate local cell shapes for Line H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: LineH1HieFE_GetLocalFacetElemShapeData
  !! Evaluate local facet shapes for Line H1 hierarchical. Not implemented.
  PROCEDURE, PUBLIC, PASS(obj) :: LineH1HieFE_GetGlobalElemShapeData
  !! Map cell shapes to physical coordinates for Line H1 hierarchical.

  !@ TriangleH1LagrangeFEMethods
  PROCEDURE, PUBLIC, PASS(obj) :: TriangleH1LagFE_GetLocalElemShapeData
  !! Evaluate local cell shapes for Triangle H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: TriangleH1LagFE_GetLocalFacetElemShapeData
  !! Evaluate local facet shapes for Triangle H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: TriangleH1LagFE_GetGlobalElemShapeData
  !! Map cell shapes to physical coordinates for Triangle H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: TriangleH1LagFE_GetGlobalFacetElemShapeData
  !! Map facet shapes and compute normals for Triangle H1 Lagrange.

  !@ TriangleH1HierarchicalFEMethods
  PROCEDURE, PUBLIC, PASS(obj) :: TriangleH1HieFE_GetLocalElemShapeData
  !! Evaluate local cell shapes for Triangle H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: TriangleH1HieFE_GetLocalFacetElemShapeData
  !! Evaluate local facet shapes for Triangle H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: TriangleH1HieFE_GetGlobalElemShapeData
  !! Map cell shapes to physical coordinates for Triangle H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: TriangleH1HieFE_GetGlobalFacetElemShapeData
  !! Map facet shapes and compute normals for Triangle H1 hierarchical.

  !@ QuadrangleH1LagrangeFEMethods
  PROCEDURE, PUBLIC, PASS(obj) :: QuadrangleH1LagFE_GetLocalElemShapeData
  !! Evaluate local cell shapes for Quadrangle H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: QuadrangleH1LagFE_GetLocalFacetElemShapeData
  !! Evaluate local facet shapes for Quadrangle H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: QuadrangleH1LagFE_GetGlobalElemShapeData
  !! Map cell shapes to physical coordinates for Quadrangle H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    QuadrangleH1LagFE_GetGlobalFacetElemShapeData
  !! Map facet shapes and compute normals for Quadrangle H1 Lagrange.

  !@ QuadrangleH1HierarchicalFEMethods
  PROCEDURE, PUBLIC, PASS(obj) :: QuadrangleH1HieFE_GetLocalElemShapeData
  !! Evaluate local cell shapes for Quadrangle H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: QuadrangleH1HieFE_GetLocalFacetElemShapeData
  !! Evaluate local facet shapes for Quadrangle H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: QuadrangleH1HieFE_GetGlobalElemShapeData
  !! Map cell shapes to physical coordinates for Quadrangle H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    QuadrangleH1HieFE_GetGlobalFacetElemShapeData
  !! Map facet shapes and compute normals for Quadrangle H1 hierarchical.

  !@ TetrahedronH1LagrangeFEMethods
  PROCEDURE, PUBLIC, PASS(obj) :: TetrahedronH1LagFE_GetLocalElemShapeData
  !! Evaluate local cell shapes for Tetrahedron H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    TetrahedronH1LagFE_GetLocalFacetElemShapeData
  !! Evaluate local facet shapes for Tetrahedron H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: TetrahedronH1LagFE_GetGlobalElemShapeData
  !! Map cell shapes to physical coordinates for Tetrahedron H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    TetrahedronH1LagFE_GetGlobalFacetElemShapeData
  !! Map facet shapes and compute normals for Tetrahedron H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: TetrahedronH1LagFE_GetEdgeElemShapeData
  !! Evaluate line shapes on one edge for Tetrahedron H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: TetrahedronH1LagFE_GetFacePermutation
  !! Order of the interior nodes of a tetrahedron face.
  PROCEDURE, PUBLIC, PASS(obj) :: TetrahedronH1LagFE_GetFacetEdgeOrient
  !! Global orientation of the edges of a tetrahedron face.

  !@ HexahedronH1LagrangeFEMethods
  PROCEDURE, PUBLIC, PASS(obj) :: HexahedronH1LagFE_GetLocalElemShapeData
  !! Evaluate local cell shapes for Hexahedron H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    HexahedronH1LagFE_GetLocalFacetElemShapeData
  !! Evaluate local facet shapes for Hexahedron H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: HexahedronH1LagFE_GetGlobalElemShapeData
  !! Map cell shapes to physical coordinates for Hexahedron H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    HexahedronH1LagFE_GetGlobalFacetElemShapeData
  !! Map facet shapes and compute normals for Hexahedron H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: HexahedronH1LagFE_GetEdgeElemShapeData
  !! Evaluate line shapes on one edge for Hexahedron H1 Lagrange.
  PROCEDURE, PUBLIC, PASS(obj) :: HexahedronH1LagFE_GetFacePermutation
  !! Order of the interior nodes of a hexahedron face.
  PROCEDURE, PUBLIC, PASS(obj) :: HexahedronH1LagFE_GetFacetEdgeOrient
  !! Global orientation of the edges of a hexahedron face.

  !@ TetrahedronH1HierarchicalFEMethods
  PROCEDURE, PUBLIC, PASS(obj) :: TetrahedronH1HieFE_GetLocalElemShapeData
  !! Evaluate local cell shapes for Tetrahedron H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    TetrahedronH1HieFE_GetLocalFacetElemShapeData
  !! Evaluate local facet shapes for Tetrahedron H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: TetrahedronH1HieFE_GetGlobalElemShapeData
  !! Map cell shapes to physical coordinates for Tetrahedron H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    TetrahedronH1HieFE_GetGlobalFacetElemShapeData
  !! Map facet shapes and compute normals for Tetrahedron H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: TetrahedronH1HieFE_GetEdgeElemShapeData
  !! Evaluate line shapes on one edge for Tetrahedron H1 hierarchical.

  !@ HexahedronH1HierarchicalFEMethods
  PROCEDURE, PUBLIC, PASS(obj) :: HexahedronH1HieFE_GetLocalElemShapeData
  !! Evaluate local cell shapes for Hexahedron H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    HexahedronH1HieFE_GetLocalFacetElemShapeData
  !! Evaluate local facet shapes for Hexahedron H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: HexahedronH1HieFE_GetGlobalElemShapeData
  !! Map cell shapes to physical coordinates for Hexahedron H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    HexahedronH1HieFE_GetGlobalFacetElemShapeData
  !! Map facet shapes and compute normals for Hexahedron H1 hierarchical.
  PROCEDURE, PUBLIC, PASS(obj) :: HexahedronH1HieFE_GetEdgeElemShapeData
  !! Evaluate line shapes on one edge for Hexahedron H1 hierarchical.
END TYPE BasisOpt_

!----------------------------------------------------------------------------
!                                                              TypeBasisOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Constant with the default values of BasisOpt_
!
! `TypeBasisOpt` is a `BasisOpt_` constant with all default values.
! Its work arrays are not allocated.
!
! Assign it to an object to copy the defaults into that object.
! The assignment does not release work arrays that the object already
! owns. Call `DEALLOCATE` to restore the defaults and release them.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Defaults_test_1.F90)
!
! See also: [[obj_Copy]], [[obj_Deallocate]]
!
TYPE(BasisOpt_), PARAMETER :: TypeBasisOpt = BasisOpt_( &
                              xij=NULL(), temp=NULL(), coeff=NULL())

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-09
! summary: Initialize basis and quadrature options
!
! Initiates the object from an element type and a basis family.
! It also initiates the quadrature options `quadOpt`.
!
! The routine does these steps:
!
! 1. It restores the defaults, as `DEALLOCATE` does.
! 2. It sets `isInit` to true and stores `elemType`, `nsd`,
!    `baseContinuity` and `baseInterpolation`.
! 3. It computes the topology, the reference dimension, the reference
!    domain and the reference vertex coordinates.
! 4. It stores the optional `ipType`, `basisType`, `alpha`, `beta`,
!    `lambda`, `dofType` and `transformType`.
! 5. It sets the orders and orientations with `SetOrder`.
! 6. It initiates `quadOpt`.
!
! In step 4, a direction array of one entry is copied to every direction
! of the reference element. If such an array has fewer entries than
! directions, the other directions keep their default values.
!
! How the order arguments are used depends on the basis family.
! See `SetOrder`.
!
! @note
! `dofType` and `transformType` are stored, but no shape function uses
! them yet.
! @endnote
!
! Debug builds check that `baseInterpolation` has 4 letters or more
! and `baseContinuity` 2 letters or more.
!
! Changes:
!   - 2026-12-21: Store `dofType` and `transformType`
!   - 2026-12-22: Debug check of the length of `baseInterpolation` and
!     `baseContinuity`
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Initiate_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Initiate_test_2.F90)
! - [test 3](|classes|BasisOpt/examples/Initiate_test_3.F90)
!
! See also: [[obj_SetOrder]], [[obj_GetParam]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate( &
    obj, elemType, nsd, baseContinuity, baseInterpolation, ipType, &
    basisType, alpha, beta, lambda, feType, dofType, transformType, order, &
    anisoOrder, cellOrder, faceOrder, edgeOrder, cellOrient, faceOrient, &
    edgeOrient, tcell, tface, tedge, errCheck, quadratureIsHomogeneous, &
    quadratureType, quadratureOrder, quadratureIsOrder, quadratureNips, &
    quadratureIsNips, quadratureAlpha, quadratureBeta, quadratureLambda, &
    isBrokenSpace)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! The basis options object.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type code from `TypeElemNameOpt`.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! Number of physical spatial dimensions.
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! Continuity name. `Initiate` keeps its first two characters, in
    !! uppercase.
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! Family name. `Initiate` keeps its first four characters, in
    !! uppercase.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ipType
    !! Interpolation point type. The default is Equidistance.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType(:)
    !! Polynomial basis codes by reference direction. The default is
    !! Monomial.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi alpha values by reference direction. The default is zero.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi beta values by reference direction. The default is zero.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical parameters by reference direction. The default is 0.5.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: feType
    !! Finite element value type code. The default is scalar.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dofType(:)
    !! Four DOF type codes. The default is [1,1,1,1].
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: transformType
    !! Transformation type code. The default is zero.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Isotropic polynomial order.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Directional polynomial degrees; one entry broadcasts over xidim.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell polynomial orders; one entry broadcasts over the active size.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Face polynomial orders, three rows and one column per active face.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Edge polynomial orders; one entry broadcasts over the active size.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientation data; one entry broadcasts over the active size.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Face orientations; shape (3, `tFace`), or one entry for broadcast.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientation data; one entry broadcasts over the active size.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tcell
    !! Active size of cell order or orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tface
    !! Active number of face columns.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tedge
    !! Active size of edge data.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! If true, it asks for extra checks in debug builds where they
    !! exist. The default is false.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsHomogeneous
    !! Whether the same quadrature settings apply in all directions.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureType(:)
    !! Quadrature rule type codes by reference direction.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureOrder(:)
    !! Quadrature accuracy orders by reference direction.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsOrder
    !! Whether quadrature is specified by accuracy order.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureNips(:)
    !! Quadrature point counts by reference direction.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsNips
    !! Whether quadrature is specified by point count.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureAlpha(:)
    !! Quadrature Jacobi alpha parameters by direction.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureBeta(:)
    !! Quadrature Jacobi beta parameters by direction.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureLambda(:)
    !! Quadrature ultraspherical parameters by direction.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isBrokenSpace
    !! If true, the space is a broken space. The default is false.
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                       Copy
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-09
! summary: Copy basis options and allocated working arrays
!
! Copies all settings, `quadOpt` and the allocated work arrays of `obj2`
! into `obj`. The copy is independent of the source.
!
! A work array that is not allocated in `obj2` is not copied. The matching
! array of `obj` stays as it was, because the routine does not release the
! arrays of `obj` first.
!
! The defined assignment `obj = obj2` calls this routine.
!
! @note
! To get an exact copy, call `DEALLOCATE` on `obj` before the copy.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Copy_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_GetParam]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! The destination object.
    CLASS(BasisOpt_), INTENT(IN) :: obj2
    !! The source object. Its allocated work arrays are copied by value.
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-09
! summary: Restore default settings and release working arrays
!
! Restores all settings of `obj` to the defaults of [[TypeBasisOpt]]
! and releases the work arrays `coeff`, `facetCoeff`, `xx`, `xij` and
! `temp`.
!
! This sets the dimensions and the DOF count to zero, clears the flags and
! restores the basis and quadrature defaults. The object can be used
! again, for example with `Initiate`.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_GetParam]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! The basis options object.
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-09
! summary: Display configuration and working-array allocation state
!
! Prints the state of the object. It prints `msg` first, then `isInit`.
!
! If the object is not initiated, the output stops after `isInit`.
! Otherwise it also prints:
!
! 1. the flags, sizes, orders and basis settings;
! 2. whether each work array is allocated, with its shape if it is;
! 3. the quadrature options `quadOpt`.
!
! The orders and orientations of edges, faces and the cell are printed
! only when they are set.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Display_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_GetParam]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno, notFull)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! The basis options object.
    CHARACTER(*), INTENT(IN) :: msg
    !! Message printed before the state of the object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! Output unit. The default is set by the `Display` routines of the
    !! base library.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: notFull
    !! Not used. It is kept for compatibility.
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                         MdEncode@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Encode selected basis options as Markdown
!
! Returns a Markdown table of selected basis settings. The table has
! 21 rows. Each row has the name of a setting and its value.
!
! The rows cover the dimension, element type, polynomial parameters,
! the basis family and the order flags.
!
! The last three rows show the active edge, face and cell orders.
! The face row has one group for each face, for example
! `(2, 2, 2), (3, 3, 3)`. A row is blank if its orders are not set.
!
! Returns:
!   ans : TYPE(String) - Markdown table of the selected basis settings
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/MdEncode_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/MdEncode_test_2.F90)
!
! See also: [[obj_ReactEncode]], [[obj_Display]]

INTERFACE
  MODULE FUNCTION obj_MdEncode(obj) RESULT(ans)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! The basis options object.
    TYPE(String) :: ans
    !! Markdown table of the selected basis settings.
  END FUNCTION obj_MdEncode
END INTERFACE

!----------------------------------------------------------------------------
!                                                       ReactEncode@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Encode selected basis options as React markup
!
! Returns the table of [[obj_MdEncode]] wrapped in a React tab item
! with the label "Finite Element". The tab item sits inside a tab group.
!
! The table has the same 21 rows as the Markdown table.
!
! Returns:
!   ans : TYPE(String) - React markup with the table of basis settings
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/ReactEncode_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/ReactEncode_test_2.F90)
!
! See also: [[obj_MdEncode]], [[obj_Display]]

INTERFACE
  MODULE FUNCTION obj_ReactEncode(obj) RESULT(ans)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! The basis options object.
    TYPE(String) :: ans
    !! React markup with the table of selected basis settings.
  END FUNCTION obj_ReactEncode
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Sets the stored configuration values that are supplied
!
! Copies each supplied argument into the matching component of `obj`.
! It passes the quadrature arguments to `quadOpt%SetParam`. It also
! passes `nsd`, `xidim`, `topoType`, `refelemCoord` and `refElemDomain`.
!
! This routine only stores values.
! It does not derive the topology, the reference coordinates, the
! activity flags, the DOF count or the shape workspaces.
! Pass values that agree with each other.
!
! If you pass an option on which the Lagrange coefficients depend, the next
! evaluation computes them again. These options are the orders, `ipType`,
! `basisType`, `alpha`, `beta`, `lambda` and the reference element.
!
! Array arguments are assigned as they are. They are not broadcast.
! `anisoOrder`, `basisType`, `alpha`, `beta` and `lambda` need three
! entries. `dofType` needs four.
!
! `faceOrder` needs three rows. Its columns go into the first columns of
! `obj%faceOrder`. Set the number of active columns with `tFaceOrder`.
!
! Debug builds check that `baseInterpolation` has 4 letters or more
! and `baseContinuity` 2 letters or more.
!
! Changes:
!   - 2026-12-16: Fixed the number of columns copied from `faceOrder`
!   - 2026-12-22: Debug check of the length of `baseInterpolation` and
!     `baseContinuity`
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/SetParam_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/SetParam_test_2.F90)
!
! See also: [[obj_Initiate]], [[obj_GetParam]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_SetParam( &
    obj, nsd, xidim, order, anisoOrder, edgeOrder, faceOrder, cellOrder, &
    fetype, elemType, topoType, elemIndx, ipType, basisType, alpha, beta, &
    lambda, dofType, transformType, refElemDomain, refelemCoord, &
    baseContinuity, baseInterpolation, isIsotropicOrder, isAnisotropicOrder, &
    isEdgeOrder, isFaceOrder, isCellOrder, tEdgeOrder, tFaceOrder, &
    tCellOrder, quadratureIsHomogeneous, quadratureType, quadratureType1, &
    quadratureType2, quadratureType3, quadratureOrder, quadratureOrder1, &
    quadratureOrder2, quadratureOrder3, quadratureIsOrder, quadratureNips, &
    quadratureNips1, quadratureNips2, quadratureNips3, quadratureIsNips, &
    quadratureAlpha, quadratureAlpha1, quadratureAlpha2, quadratureAlpha3, &
    quadratureBeta, quadratureBeta1, quadratureBeta2, quadratureBeta3, &
    quadratureLambda, quadratureLambda1, quadratureLambda2, &
    quadratureLambda3, &
    isBrokenSpace)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nsd
    !! Number of spatial dimensions. Also passed to the quadrature options.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: xidim
    !! Dimension of the reference element. Also passed to the quadrature
    !! options.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Isotropic polynomial order. The flag `isIsotropicOrder` is not
    !! changed.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Polynomial order in each direction, `SIZE(anisoOrder) = 3`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Edge orders. Copied into the first `SIZE(edgeOrder)` entries.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Face orders, with three rows and one column per face. Copied into the
    !! first `SIZE(faceOrder, 2)` columns.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell orders. Copied into the first `SIZE(cellOrder)` entries.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fetype
    !! Finite element type code.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elemType
    !! Element type code, from `TypeElemNameOpt`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: topoType
    !! Topology type of the element. Also passed to the quadrature options.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elemIndx
    !! Index of the reference element.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ipType
    !! Interpolation point type.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType(:)
    !! Basis type in each direction, `SIZE(basisType) = 3`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi parameter alpha in each direction, `SIZE(alpha) = 3`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi parameter beta in each direction, `SIZE(beta) = 3`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical parameter in each direction, `SIZE(lambda) = 3`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dofType(:)
    !! DOF type codes, `SIZE(dofType) = 4`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: transformType
    !! Transformation type code.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: baseContinuity
    !! Continuity name, such as `"H1"`. Only the first two characters are
    !! stored.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: baseInterpolation
    !! Interpolation family name, such as `"Lagrange"`. Only the first four
    !! characters are stored.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refElemDomain
    !! Domain of the reference element. Only the first character is stored.
    !! Also passed to the quadrature options.
    REAL(DFP), INTENT(IN), OPTIONAL :: refelemCoord(:, :)
    !! Coordinates of the reference element. It must have the shape of
    !! `obj%refelemCoord`. Also passed to the quadrature options.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isIsotropicOrder
    !! If true, the isotropic order is active.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isAnisotropicOrder
    !! If true, the anisotropic orders are active.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isEdgeOrder
    !! If true, the edge orders are active.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isFaceOrder
    !! If true, the face orders are active.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isCellOrder
    !! If true, the cell orders are active.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdgeOrder
    !! Number of active edge orders.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFaceOrder
    !! Number of active face orders (columns).
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCellOrder
    !! Number of active cell orders.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsHomogeneous
    !! If true, all directions share the same quadrature settings.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature type in each direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! Quadrature type in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! Quadrature type in direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType3
    !! Quadrature type in direction 3.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder(:)
    !! Quadrature order in each direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder1
    !! Quadrature order in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder2
    !! Quadrature order in direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder3
    !! Quadrature order in direction 3.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsOrder
    !! If true, the quadrature is given by its order.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureNips(:)
    !! Number of quadrature points in each direction.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureNips1
    !! Number of quadrature points in direction 1.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureNips2
    !! Number of quadrature points in direction 2.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureNips3
    !! Number of quadrature points in direction 3.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsNips
    !! If true, the quadrature is given by its number of points.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureAlpha(:)
    !! Jacobi parameter alpha of the quadrature in each direction.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureAlpha1
    !! Jacobi parameter alpha of the quadrature in direction 1.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureAlpha2
    !! Jacobi parameter alpha of the quadrature in direction 2.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureAlpha3
    !! Jacobi parameter alpha of the quadrature in direction 3.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureBeta(:)
    !! Jacobi parameter beta of the quadrature in each direction.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureBeta1
    !! Jacobi parameter beta of the quadrature in direction 1.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureBeta2
    !! Jacobi parameter beta of the quadrature in direction 2.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureBeta3
    !! Jacobi parameter beta of the quadrature in direction 3.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureLambda(:)
    !! Ultraspherical parameter of the quadrature in each direction.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureLambda1
    !! Ultraspherical parameter of the quadrature in direction 1.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureLambda2
    !! Ultraspherical parameter of the quadrature in direction 2.
    REAL(DFP), INTENT(IN), OPTIONAL :: quadratureLambda3
    !! Ultraspherical parameter of the quadrature in direction 3.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isBrokenSpace
    !! If true, the space is a broken space.
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                              SetCellOrientation@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Sets the cell orientation data and its active flag
!
! Copies `cellOrient` into `obj` and sets `obj%isCellOrient` to true.
! A single entry is copied to every active position.
! If `cellOrient` has fewer entries than active positions, the other
! positions keep their values.
!
! If `cellOrient` is absent, it sets `obj%isCellOrient` to false.
! The stored values and the active size stay as they are.
!
! If `tCell` is present, it also sets `obj%tCellOrder`.
! The cell orders share this size.
!
! It does not recompute the DOF count.
!
! @note
! In a broken space, this routine sets `obj%isCellOrient` to false and
! returns. It stores nothing.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/SetCellOrientation_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_SetCellOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetCellOrientation(obj, cellOrient, tCell, errCheck)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientations. A single entry is copied to all `tCell` positions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Number of cell orientations. It sets `obj%tCellOrder`.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! If true, checks the arguments in debug builds. Default is `.FALSE.`.
    !! The checks need `cellOrient` and `tCell`.
    !! The size of `cellOrient` must be at least `tCell`.
  END SUBROUTINE obj_SetCellOrientation
END INTERFACE

!----------------------------------------------------------------------------
!                                               SetFaceOrientation@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Sets the face orientation data and its active flag
!
! Copies `faceOrient` into `obj` and sets `obj%isFaceOrient` to true.
! A single entry is copied to every active position.
!
! If `faceOrient` is absent, it sets `obj%isFaceOrient` to false.
! The stored values and the active size stay as they are.
!
! If `tFace` is present, it also sets `obj%tFaceOrder`.
! The face orders share this size.
!
! It does not recompute the DOF count.
!
! @note
! In a broken space, this routine sets `obj%isFaceOrient` to false and
! returns. It stores nothing.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/SetFaceOrientation_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_SetFaceOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetFaceOrientation(obj, faceOrient, tFace, errCheck)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Face orientations, shape `(3, tFace)`. A single entry is copied to
    !! all positions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of face orientations (columns). It sets `obj%tFaceOrder`.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! If true, checks the arguments in debug builds. Default is `.FALSE.`.
    !! The checks run only if `obj%xidim >= 2`. They need `tFace` and
    !! `faceOrient` with three rows and at least `tFace` columns.
  END SUBROUTINE obj_SetFaceOrientation
END INTERFACE

!----------------------------------------------------------------------------
!                                              SetEdgeOrientation@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Sets the edge orientation data and its active flag
!
! Copies `edgeOrient` into `obj` and sets `obj%isEdgeOrient` to true.
! A single entry is copied to every active position.
! If `edgeOrient` has fewer entries than active positions, the other
! positions keep their values.
!
! If `edgeOrient` is absent, it sets `obj%isEdgeOrient` to false.
! The stored values and the active size stay as they are.
!
! If `tEdge` is present, it also sets `obj%tEdgeOrder`.
! The edge orders share this size.
!
! It does not recompute the DOF count.
!
! @note
! In a broken space, this routine sets `obj%isEdgeOrient` to false and
! returns. It stores nothing.
! @endnote
!
! See also: [[obj_Initiate]], [[obj_SetEdgeOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetEdgeOrientation(obj, edgeOrient, tEdge, errCheck)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientations. A single entry is copied to all `tEdge` positions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Number of edge orientations. It sets `obj%tEdgeOrder`.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! If true, checks the arguments in debug builds. Default is `.FALSE.`.
    !! The checks run only if `obj%xidim >= 3`. They need `edgeOrient` and
    !! `tEdge`. The size of `edgeOrient` must be at least `tEdge`.
  END SUBROUTINE obj_SetEdgeOrientation
END INTERFACE

!----------------------------------------------------------------------------
!                                                    FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Fixes the orientation of line connectivity
!
! This routine does nothing. A line needs no fix of `nptrs`.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Line/FixOrientOfNptrs_test_1.F90)
!
! See also: [[obj_Initiate]], [[Triangle_FixOrientOfNptrs]]

INTERFACE
  MODULE SUBROUTINE Line_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node numbers of the element. Not changed.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Size of `nptrs`. Not used.
  END SUBROUTINE Line_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                    FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Fixes the orientation of quadrangle connectivity
!
! Reverses the node numbers of each edge whose orientation is `-1`.
! Edge `i` is reversed if `obj%faceOrient(1, i)` is `-1`.
!
! The array `nptrs` holds 4 vertices, then the nodes inside each edge,
! then the nodes inside the element. Only the edge blocks change.
! Edges 1 and 3 have `p - 1` interior nodes. Edges 2 and 4 have `q - 1`.
! Here `p` and `q` are the orders in x and y. Both are `obj%order` if the
! order is isotropic. Otherwise they come from `obj%anisoOrder`.
!
! Nothing changes if neither `p` nor `q` is greater than 2.
! Nothing changes if `p` or `q` is zero.
! Nothing changes if the face orientation is not active.
!
! @note
! In a broken space the face orientation is never active, so `nptrs`
! stays as it is.
! @endnote
!
! Changes:
!   - 2026-12-16: Use the anisotropic orders
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Quadrangle/Quadrangle_FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Quadrangle/Quadrangle_FixOrientOfNptrs_test_2.F90)
!
! See also: [[obj_Initiate]], [[obj_SetFaceOrientation]]

INTERFACE
  MODULE SUBROUTINE Quadrangle_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node numbers of the element. The edge blocks are reversed in place.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Size of `nptrs`. Not used.
  END SUBROUTINE Quadrangle_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                    FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Fixes the orientation of triangle connectivity
!
! Reverses the node numbers of each edge whose orientation is `-1`.
! Edge `i` is reversed if `obj%faceOrient(1, i)` is `-1`.
!
! The array `nptrs` holds 3 vertices, then the nodes inside each edge,
! then the nodes inside the element. Each edge has one interior node less
! than the order. Only these edge blocks change.
! The order is `obj%order`. It is `obj%anisoOrder(1)` if the anisotropic
! order is set.
!
! Nothing changes if the order is not greater than 2.
! Nothing changes if the face orientation is not active.
!
! @note
! In a broken space the face orientation is never active, so `nptrs`
! stays as it is.
! @endnote
!
! Changes:
!   - 2026-12-16: Use the anisotropic order
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Triangle/Triangle_FixOrientOfNptrs_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_SetFaceOrientation]]

INTERFACE
  MODULE SUBROUTINE Triangle_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node numbers of the element. The edge blocks are reversed in place.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Size of `nptrs`. Not used.
  END SUBROUTINE Triangle_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                    FixOrientOfNptrs@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Fixes the orientation of tetrahedron connectivity
!
! `nptrs` holds the global DOF numbers of the element as given by the
! connectivity, so that each edge and face block runs in the order of
! its global DOFs. The routine puts them in the order of the local
! interpolation points: afterwards, `nptrs(j)` is the global DOF of
! local node `j`.
!
! The array `nptrs` holds 4 vertices, then the nodes inside each of the
! six edges, then the nodes inside the four faces and the cell. The
! edges are 1-2, 1-3, 1-4, 2-3, 2-4 and 3-4. Each edge has one interior
! node less than the order. Each face has `(order - 1) * (order - 2) / 2`
! interior nodes. The order is `obj%order`. It is `obj%anisoOrder(1)` if
! the anisotropic order is set.
!
! 1. If the order is above 2 and the edge orientation is active, it
!    reverses the nodes of each edge `i` with `obj%edgeOrient(i)` equal
!    to `-1`.
! 2. If the order is above 3 and the face orientation is active, it
!    reorders the nodes of each face by
!    [[TetrahedronH1LagFE_GetFacePermutation]]. Entry `k` of a face block
!    moves to its entry `perm(k)`, because local node `perm(k)` sits at
!    global face DOF `k`.
!
! The vertex and cell entries stay unchanged.
!
! Changes:
!   - 2026-12-17: Reorders the face nodes from order 4 on.
!
! @note
! In a broken space the edge orientation is never active, so `nptrs`
! stays as it is.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Tetrahedron/Tetrahedron_FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Tetrahedron/Tetrahedron_FixOrientOfNptrs_test_2.F90)
!   face nodes at order 4
!
! See also: [[obj_SetEdgeOrientation]], [[Triangle_FixOrientOfNptrs]],
! [[TetrahedronH1LagFE_GetFacePermutation]]

INTERFACE
  MODULE SUBROUTINE Tetrahedron_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node numbers of the element. The edge blocks are reversed in place.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Size of `nptrs`. Not used.
  END SUBROUTINE Tetrahedron_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                     Hexahedron_FixOrientOfNptrs@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Reorder hexahedron node numbers for the orientation
!
! On input, `nptrs` holds the node numbers of a hexahedron, in the order
! of its global DOFs. The routine puts them in the order of the local
! interpolation points: afterwards, `nptrs(j)` is the global DOF of local
! node `j`.
!
! The array `nptrs` holds 8 vertices, then the nodes inside each of the
! twelve edges, then the nodes inside the six faces and the cell. The
! edges are 1-2, 1-4, 1-5, 2-3, 2-6, 3-4, 3-7, 4-8, 5-6, 5-8, 6-7 and
! 7-8. An edge along direction `k` has `order(k) - 1` interior nodes. The
! orders are `obj%anisoOrder(1:3)` if the anisotropic order is set, else
! `obj%order` in every direction.
!
! The routine changes `nptrs` only if all orders are positive and one is
! above 2. The vertex and cell entries stay unchanged.
!
! 1. If the edge orientation is active, it reverses the nodes of each
!    edge `i` with `obj%edgeOrient(i)` equal to `-1`.
! 2. If the face orientation is active, it reorders the nodes of each
!    face by [[HexahedronH1LagFE_GetFacePermutation]]. Entry `k` of a
!    face block moves to its entry `perm(k)`, because local node
!    `perm(k)` sits at global face DOF `k`.
!
! Changes:
!   - 2026-12-19: Reorders the face nodes from order 3 on.
!
! @note
! In a broken space the edge and face orientations are never active, so
! `nptrs` stays as it is.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Hexahedron/Hexahedron_FixOrientOfNptrs_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Hexahedron/Hexahedron_FixOrientOfNptrs_test_2.F90)
!   face nodes
!
! See also: [[obj_SetEdgeOrientation]], [[obj_SetFaceOrientation]],
! [[Quadrangle_FixOrientOfNptrs]],
! [[HexahedronH1LagFE_GetFacePermutation]],
! [[HexahedronH1LagFE_GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE Hexahedron_FixOrientOfNptrs(obj, nptrs, tsize)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! Node numbers of the element. The edge blocks are reversed in place.
    INTEGER(I4B), INTENT(IN) :: tsize
    !! Size of `nptrs`. Not used.
  END SUBROUTINE Hexahedron_FixOrientOfNptrs
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Sets the approximation orders and the DOF count
!
! What it does depends on the first letter of `obj%baseInterpolation`.
!
! For a Lagrange basis, it does these steps.
!
! 1. Sets the cell, face and edge orientations that are supplied.
! 2. Sets the isotropic order from `order`, and the DOF count.
! 3. Sets the anisotropic orders from `anisoOrder`, and the DOF count.
!
! The Lagrange branch ignores `cellOrder`, `faceOrder` and `edgeOrder`.
!
! For a hierarchical basis, it does these steps.
!
! 1. Sets the cell, face and edge orientations that are supplied.
! 2. Sets the cell, face and edge orders that are supplied.
! 3. Computes the DOF count from the stored orders.
!
! The hierarchical branch ignores `order` and `anisoOrder`.
!
! Any other family is an error in debug builds. Otherwise nothing happens.
!
! @note
! Setting the isotropic order switches off the anisotropic orders, and
! the reverse. In the Lagrange branch, if you pass neither `order` nor
! `anisoOrder`, both flags become false.
! @endnote
!
! @note
! The sizes `tcell`, `tface` and `tedge` are shared by the orders and the
! orientations of the same entity.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/SetOrder_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/SetOrder_test_2.F90)
!
! See also: [[obj_Initiate]], [[obj_GetParam]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, cellOrient, &
    faceOrient, edgeOrient, tcell, tface, tedge, errCheck)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Isotropic polynomial order. Used by a Lagrange basis.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Polynomial order in each direction. Used by a Lagrange basis.
    !! A single entry is copied to all `obj%xidim` directions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell orders. Used by a hierarchical basis. A single entry is copied
    !! to all `tcell` positions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Face orders, shape `(3, tface)`. Used by a hierarchical basis.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Edge orders. Used by a hierarchical basis. A single entry is copied
    !! to all `tedge` positions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientations. A single entry is copied to all `tcell` positions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Face orientations, shape `(3, tface)`. A single entry is copied to
    !! all positions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! Edge orientations. A single entry is copied to all `tedge` positions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tcell
    !! Number of cell orders and orientations.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tface
    !! Number of face orders and orientations (columns).
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tedge
    !! Number of edge orders and orientations.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! If true, checks the arguments in debug builds. Default is `.FALSE.`.
    !! The Lagrange branch does not check the orientations.
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetCellOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Sets the cell order data and its active flag
!
! Copies `cellOrder` into `obj` and sets `obj%isCellOrder` to true.
! A single entry is copied to every active position.
! If `cellOrder` has fewer entries than active positions, the other
! positions keep their values.
!
! If `cellOrder` is absent, it sets `obj%isCellOrder` to false.
! The stored values and the active size stay as they are.
!
! If `tCell` is present, it also sets `obj%tCellOrder`.
! The cell orientations share this size.
!
! It does not recompute the DOF count.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/SetCellOrder_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/SetCellOrder_test_2.F90)
!
! See also: [[obj_Initiate]], [[obj_GetParam]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_SetCellOrder(obj, cellOrder, tCell, errCheck)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell orders. A single entry is copied to all `tCell` positions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Number of cell orders. It sets `obj%tCellOrder`.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! If true, checks the arguments in debug builds. Default is `.FALSE.`.
    !! The checks need `cellOrder` and `tCell`.
    !! The size of `cellOrder` must be at least `tCell`.
  END SUBROUTINE obj_SetCellOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetFaceOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Sets the face order data and its active flag
!
! Copies `faceOrder` into `obj` and sets `obj%isFaceOrder` to true.
! A single entry is copied to every active position.
!
! If `faceOrder` is absent, it sets `obj%isFaceOrder` to false.
! The stored values and the active size stay as they are.
!
! If `tFace` is present, it also sets `obj%tFaceOrder`.
! The face orientations share this size.
!
! It does not recompute the DOF count.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/SetFaceOrder_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_GetParam]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_SetFaceOrder(obj, faceOrder, tFace, errCheck)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Face orders, shape `(3, tFace)`. A single entry is copied to all
    !! positions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of face orders (columns). It sets `obj%tFaceOrder`.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! If true, checks the arguments in debug builds. Default is `.FALSE.`.
    !! The checks run only if `obj%xidim >= 2`. They need `tFace` and
    !! `faceOrder` with three rows and at least `tFace` columns.
  END SUBROUTINE obj_SetFaceOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetEdgeOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Set the polynomial orders of the edges
!
! Stores the edge orders of `obj`.
! The edge flag is true if `edgeOrder` is present.
! Otherwise the flag becomes false and the stored orders stay as they are.
!
! If `tEdge` is present, it becomes the number of active edge orders.
! If `edgeOrder` is present, its values are copied into `obj`.
! A single entry is copied to all `tEdge` edges.
! If `edgeOrder` has fewer than `tEdge` entries, the other edges keep
! their orders.
!
! The routine does not compute the DOF count.
!
! @note
! With `errCheck` true, a debug build checks the arguments.
! The checks run only if `obj%xidim` is at least 3.
! They need `edgeOrder` and `tEdge`, and `edgeOrder` must hold at least
! `tEdge` entries.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/SetEdgeOrder_test_1.F90)
!
! See also: [[obj_SetFaceOrder]], [[obj_SetCellOrder]], [[obj_SetOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetEdgeOrder(obj, edgeOrder, tEdge, errCheck)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Polynomial order of each edge.
    !! Pass one entry for all edges, or one entry for each edge.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Number of active edge orders. It sets `obj%tEdgeOrder`.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! If true, checks the arguments in debug builds. Default is `.FALSE.`.
  END SUBROUTINE obj_SetEdgeOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                SetIsotropicOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-14
! summary: Set one Lagrange order for all directions
!
! Sets the isotropic order of `obj` and the number of DOF.
! The isotropic flag is true if `order` is present.
! Otherwise the flag becomes false and nothing else changes.
!
! If `order` is present, the routine does these steps.
!
! 1. It resets the anisotropic order.
! 2. It stores `order`.
! 3. It computes the DOF count from `order` and the element topology.
!
! The Lagrange coefficients are computed again only if the order changes.
!
! @note
! `errCheck` is not used.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/SetIsotropicOrder_test_1.F90)
!
! See also: [[obj_SetAnisotropicOrder]], [[obj_SetOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetIsotropicOrder(obj, order, errCheck)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Polynomial order used in every direction.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Not used.
  END SUBROUTINE obj_SetIsotropicOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                              SetAnisotropicOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-14
! summary: Set a different Lagrange order in each direction
!
! Sets the anisotropic order of `obj` and the number of DOF.
! The anisotropic flag is true if `anisoOrder` is present.
! Otherwise the flag becomes false and nothing else changes.
!
! If `anisoOrder` is present, the routine does these steps.
!
! 1. It resets the isotropic order.
! 2. It stores the first `obj%xidim` entries of `anisoOrder`.
!    A single entry is copied to every direction.
!    If `anisoOrder` has fewer entries, the other directions keep their
!    orders.
! 3. It computes the DOF count from the stored orders and the element
!    topology.
!
! The Lagrange coefficients are computed again only if an order changes.
!
! @note
! `errCheck` is not used.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/SetAnisotropicOrder_test_1.F90)
!
! See also: [[obj_SetIsotropicOrder]], [[obj_SetOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetAnisotropicOrder(obj, anisoOrder, errCheck)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Polynomial order in each direction.
    !! Pass one entry for all directions, or one for each direction.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Not used.
  END SUBROUTINE obj_SetAnisotropicOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                          Line_SetQuadratureOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the quadrature order of accuracy for a line
!
! Sets the order of accuracy of the quadrature rule of the line to `order`.
! The call is passed on to the quadrature options stored in `obj`.
! The approximation orders do not change.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Line_SetQuadratureOrder_test_1.F90)
!
! See also: [[obj_Initiate]], [[Line_SetQuadratureType]]

INTERFACE
  MODULE SUBROUTINE Line_SetQuadratureOrder(obj, order)
    CLASS(BasisOpt_), INTENT(inout) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(IN) :: order
    !! Order of accuracy of the quadrature rule.
  END SUBROUTINE Line_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                      Triangle_SetQuadratureOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the quadrature order of accuracy for a triangle
!
! Sets the order of accuracy of the quadrature rule of the triangle to
! `order` in every direction.
! The call is passed on to the quadrature options stored in `obj`.
! The approximation orders do not change.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Triangle_SetQuadratureOrder_test_1.F90)
!
! See also: [[obj_Initiate]], [[Line_SetQuadratureOrder]]

INTERFACE
  MODULE SUBROUTINE Triangle_SetQuadratureOrder(obj, order)
    CLASS(BasisOpt_), INTENT(inout) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(IN) :: order
    !! Order of accuracy of the quadrature rule.
  END SUBROUTINE Triangle_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                   Tetrahedron_SetQuadratureOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Set the quadrature order of accuracy for a tetrahedron
!
! Sets the order of accuracy of the quadrature rule of the tetrahedron to
! `order` in every direction.
! The call is passed on to the quadrature options stored in `obj`.
! The approximation orders do not change.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Tetrahedron/Tetrahedron_GetQuadraturePoints_test_1.F90)
!
! See also: [[obj_Initiate]], [[Triangle_SetQuadratureOrder]]

INTERFACE
  MODULE SUBROUTINE Tetrahedron_SetQuadratureOrder(obj, order)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(IN) :: order
    !! Order of accuracy of the quadrature rule.
  END SUBROUTINE Tetrahedron_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                    Hexahedron_SetQuadratureOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Set the quadrature order of accuracy for a hexahedron
!
! Sets the order of accuracy of the quadrature rule of the hexahedron.
! The call is passed on to the quadrature options stored in `obj`.
! [[QuadratureOpt_:Hexahedron_SetOrder]] describes how the arguments
! set the three directions.
! The approximation orders do not change.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Hexahedron/Hexahedron_GetQuadraturePoints_test_1.F90)
!
! See also: [[obj_Initiate]], [[Quadrangle_SetQuadratureOrder]]

INTERFACE
  MODULE SUBROUTINE Hexahedron_SetQuadratureOrder(obj, order, order1, &
                                                  order2, order3)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! Order of accuracy with one entry or one entry per direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order1
    !! Order of accuracy in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order2
    !! Order of accuracy in direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order3
    !! Order of accuracy in direction 3.
  END SUBROUTINE Hexahedron_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                    Quadrangle_SetQuadratureOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the quadrature order of accuracy for a quadrangle
!
! Sets the order of accuracy of the quadrature rule of the quadrangle.
! The call is passed on to the quadrature options stored in `obj`.
! The approximation orders do not change.
!
! Give the orders in one of these ways.
!
! 1. `order` with one entry sets both directions to that entry.
! 2. `order` with two entries sets the two directions separately.
! 3. `order1` and `order2` set the two directions separately.
! 4. A single `order1` or `order2` sets its own direction.
!    The other direction changes only if the rule is not homogeneous.
!
! @note
! Pass at least one of `order`, `order1` and `order2`.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Quadrangle_SetQuadratureOrder_test_1.F90)
!
! See also: [[obj_Initiate]], [[Line_SetQuadratureOrder]]

INTERFACE
  MODULE SUBROUTINE Quadrangle_SetQuadratureOrder(obj, order, order1, order2)
    CLASS(BasisOpt_), INTENT(inout) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! Order of accuracy with one entry or one entry per direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order1
    !! Order of accuracy in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order2
    !! Order of accuracy in direction 2.
  END SUBROUTINE Quadrangle_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                           ResetAnisotropicOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-12
! summary: Reset the anisotropic orders to their default
!
! Sets `obj%anisoOrder` and `obj%isAnisotropicOrder` to the defaults of
! `TypeBasisOpt`.
! It does not change the DOF count or the isotropic order.
!
! This binding is private. `SetIsotropicOrder` calls it.
!
! See also: [[obj_SetAnisotropicOrder]], [[obj_ResetIsotropicOrder]]

INTERFACE
  MODULE SUBROUTINE obj_ResetAnisotropicOrder(obj)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
  END SUBROUTINE obj_ResetAnisotropicOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                           ResetIsotropicOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-12
! summary: Reset the isotropic order to its default
!
! Sets `obj%order` and `obj%isIsotropicOrder` to the defaults of
! `TypeBasisOpt`.
! It does not change the DOF count or the anisotropic order.
!
! This binding is private. `SetAnisotropicOrder` calls it.
!
! See also: [[obj_SetIsotropicOrder]], [[obj_ResetAnisotropicOrder]]

INTERFACE
  MODULE SUBROUTINE obj_ResetIsotropicOrder(obj)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
  END SUBROUTINE obj_ResetIsotropicOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                      SetTotalDOF@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-12
! summary: Set the stored number of degrees of freedom (DOF)
!
! Stores `tdof` as the DOF count of `obj`.
! It does not check the value against the element or the orders.
! It does not change the orders or the activity flags.
!
! @note
! Later calls to `SetOrder`, `SetIsotropicOrder` or
! `SetAnisotropicOrder` overwrite the stored value.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/SetTotalDOF_test_1.F90)
!
! See also: [[obj_SetOrder]], [[obj_SetIsotropicOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetTotalDOF(obj, tdof)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(IN) :: tdof
    !! Number of DOF to store in `obj%tdof`.
  END SUBROUTINE obj_SetTotalDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                           Line_SetQuadratureType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the quadrature type for a line
!
! Sets the quadrature rule type of the line element to `quadratureType`.
! The call is passed on to the quadrature options stored in `obj`.
! The accuracy of the rule does not change.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Line_SetQuadratureType_test_1.F90)
!
! See also: [[obj_Initiate]], [[Line_SetQuadratureOrder]]

INTERFACE
  MODULE SUBROUTINE Line_SetQuadratureType(obj, quadratureType)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! Quadrature rule type code. It applies to the line direction.
  END SUBROUTINE Line_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                       Triangle_SetQuadratureType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set Quadrature Type for a triangle
!
! Sets the quadrature type of a triangle to `quadratureType`.
! The call goes to the quadrature options stored in `obj`.
! The type applies to every direction.
! The basis family does not change.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Triangle_SetQuadratureType_test_1.F90)
!
! See also: [[Quadrangle_SetQuadratureType]], [[Line_SetQuadratureType]]

INTERFACE
  MODULE SUBROUTINE Triangle_SetQuadratureType(obj, quadratureType)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! Quadrature type code.
  END SUBROUTINE Triangle_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                    Tetrahedron_SetQuadratureType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Set Quadrature Type for a tetrahedron
!
! Sets the quadrature type of a tetrahedron to `quadratureType`.
! The call goes to the quadrature options stored in `obj`.
! The type applies to every direction.
! The basis family does not change.
!
! @note
! The tetrahedron rules of easifemBase do not use the quadrature type.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Tetrahedron/Tetrahedron_GetQuadraturePoints_test_1.F90)
!
! See also: [[Triangle_SetQuadratureType]]

INTERFACE
  MODULE SUBROUTINE Tetrahedron_SetQuadratureType(obj, quadratureType)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! Quadrature type code.
  END SUBROUTINE Tetrahedron_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                     Hexahedron_SetQuadratureType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Set Quadrature Type for a hexahedron
!
! Sets the quadrature type of a hexahedron.
! The call goes to the quadrature options stored in `obj`.
! [[QuadratureOpt_:Hexahedron_SetQuadratureType]] describes how the
! arguments set the three directions.
! The basis family does not change.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Hexahedron/Hexahedron_GetQuadraturePoints_test_1.F90)
!
! See also: [[Quadrangle_SetQuadratureType]]

INTERFACE
  MODULE SUBROUTINE Hexahedron_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2, quadratureType3)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature type codes, one entry or one entry per direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! Quadrature type code in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! Quadrature type code in direction 2.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType3
    !! Quadrature type code in direction 3.
  END SUBROUTINE Hexahedron_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                     Quadrangle_SetQuadratureType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set Quadrature Type for a quadrangle
!
! Sets the quadrature type in the two directions of a quadrangle.
! The call goes to the quadrature options stored in `obj`.
! The basis family does not change.
!
! 1. If `quadratureType` has one entry, both directions get it.
! 2. If `quadratureType` has more entries, directions 1 and 2 get the
!    first two.
! 3. If `quadratureType1` and `quadratureType2` are both present,
!    they set directions 1 and 2.
! 4. If only one of them is present and the quadrature is homogeneous,
!    both directions get that value.
! 5. If only one of them is present and the quadrature is not
!    homogeneous, only its own direction changes.
!
! The quadrature is homogeneous after step 1. It is not homogeneous
! after steps 2 and 3.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Quadrangle_SetQuadratureType_test_1.F90)
!
! See also: [[Triangle_SetQuadratureType]], [[Line_SetQuadratureType]]

INTERFACE
  MODULE SUBROUTINE Quadrangle_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature type codes, one or two entries.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! Quadrature type code in direction 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! Quadrature type code in direction 2.
  END SUBROUTINE Quadrangle_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetTotalFace@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-30
! summary: Return the number of reference facets
!
! Returns the number of facets of the reference element.
! A facet is an edge in 2D and a face in 3D.
! The count follows from the stored topology code.
!
! Returns:
! ans : INTEGER(I4B) - Number of facets of the reference element.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetTotalFace_test_1.F90)
!
! See also: [[obj_GetTotalVertex]], [[obj_Initiate]]

INTERFACE
  MODULE FUNCTION obj_GetTotalFace(obj) RESULT(ans)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    INTEGER(I4B) :: ans
    !! Number of facets for the stored reference topology.
  END FUNCTION obj_GetTotalFace
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetTotalVertex@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-30
! summary: Return the number of reference vertices
!
! Returns the number of vertices of the reference element.
! The count follows from the stored topology code.
! It does not count other interpolation points.
!
! Returns:
! ans : INTEGER(I4B) - Number of reference vertices.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetTotalVertex_test_1.F90)
!
! See also: [[obj_GetTotalFace]], [[obj_GetRefElemCoord]]

INTERFACE
  MODULE FUNCTION obj_GetTotalVertex(obj) RESULT(ans)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    INTEGER(I4B) :: ans
    !! Number of reference vertices.
  END FUNCTION obj_GetTotalVertex
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetNSD@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-30
! summary: Return the physical spatial dimension
!
! Returns the number of spatial dimensions that `obj` stores.
! This is the dimension of the physical space.
! It can differ from the dimension of the reference element.
!
! Returns:
! ans : INTEGER(I4B) - Physical spatial dimension.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetNSD_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetNSD(obj) RESULT(ans)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    INTEGER(I4B) :: ans
    !! Physical spatial dimension.
  END FUNCTION obj_GetNSD
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetRefElemCoord@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Copy reference vertex coordinates
!
! Copies the coordinates of the reference element vertices into `ans`.
! Each column of `ans` is one vertex.
! The routine writes three rows and one column for each vertex.
! It leaves the other entries of `ans` unchanged.
!
! The coordinates belong to the vertices only.
! They do not include other interpolation points.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetRefElemCoord_test_1.F90)
!
! See also: [[obj_GetTotalVertex]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_GetRefElemCoord(obj, ans, nrow, ncol)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Vertex coordinates.
    !! It needs at least 3 rows and one column for each vertex.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of rows written to `ans`. It is always 3.
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of columns written to `ans`. It is the number of vertices.
  END SUBROUTINE obj_GetRefElemCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetParam@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Read selected stored configuration values
!
! Copies the stored values that you ask for. Every argument except
! `obj` is optional. Arguments you leave out are not touched.
!
! Output arrays must be large enough.
! `anisoOrder`, `basisType`, `alpha`, `beta` and `lambda` are copied
! whole, so they need three entries. `dofType` needs four entries.
!
! The routine copies only the active part of the order arrays.
! `edgeOrder` and `cellOrder` get one value for each of `tEdgeOrder`
! and `tCellOrder`. `faceOrder` gets `tFaceOrder` columns of three
! values. The rest of these arrays stays unchanged.
!
! The `quadrature*` arguments come from the quadrature options of `obj`.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetParam_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_GetParam( &
    obj, nsd, order, anisoOrder, edgeOrder, faceOrder, cellOrder, fetype, &
    elemType, topoType, elemIndx, ipType, basisType, alpha, beta, lambda, &
    dofType, transformType, refElemDomain, baseContinuity, &
    baseInterpolation, isIsotropicOrder, isAnisotropicOrder, isEdgeOrder, &
    isFaceOrder, isCellOrder, tEdgeOrder, tFaceOrder, tCellOrder, &
    quadratureIsHomogeneous, quadratureType, quadratureOrder, &
    quadratureNips, quadratureIsOrder, quadratureIsNips, quadratureAlpha, &
    quadratureBeta, quadratureLambda, isBrokenSpace)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nsd
    !! Number of physical spatial dimensions.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: order
    !! Isotropic polynomial order.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: anisoOrder(3)
    !! Polynomial orders in the three directions.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: edgeOrder(:)
    !! Polynomial orders of the edges.
    !! The routine writes the first `tEdgeOrder` entries.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: faceOrder(:, :)
    !! Polynomial orders of the faces, three rows for each face.
    !! The routine writes the first `tFaceOrder` columns.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: cellOrder(:)
    !! Polynomial orders of the cell.
    !! The routine writes the first `tCellOrder` entries.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: fetype
    !! Finite element value type code. The default is scalar.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: elemType
    !! Element type code, as in `TypeElemNameOpt`.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: topoType
    !! Reference element topology code.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: elemIndx
    !! Reference element index.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ipType
    !! Interpolation point type code.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: basisType(:)
    !! Polynomial basis codes, one for each direction, size 3.
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alpha(:)
    !! Jacobi parameter `alpha`, size 3.
    REAL(DFP), OPTIONAL, INTENT(OUT) :: beta(:)
    !! Jacobi parameter `beta`, size 3.
    REAL(DFP), OPTIONAL, INTENT(OUT) :: lambda(:)
    !! Ultraspherical parameter `lambda`, size 3.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: dofType(:)
    !! Four DOF type codes, size 4.
    !! The default is `[1, 1, 1, 1]`.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: transformType
    !! Transformation type code. The default is zero.
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: baseContinuity
    !! Continuity name, for example `"H1"`.
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: baseInterpolation
    !! Basis family name, for example `"LAGR"`.
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: refElemDomain
    !! Reference domain code. It holds one character.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isIsotropicOrder
    !! True if one isotropic order is in use.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isAnisotropicOrder
    !! True if directional orders are in use.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isEdgeOrder
    !! True if edge orders are in use.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isFaceOrder
    !! True if face orders are in use.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isCellOrder
    !! True if cell orders are in use.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: tEdgeOrder
    !! Number of stored edge orders.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: tFaceOrder
    !! Number of stored face-order columns.
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: tCellOrder
    !! Number of stored cell orders.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: quadratureIsHomogeneous
    !! True if the quadrature settings are the same in all directions.
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: quadratureType(:)
    !! Quadrature type codes, one for each direction.
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: quadratureOrder(:)
    !! Quadrature orders, one for each direction.
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: quadratureNips(:)
    !! Numbers of quadrature points, one for each direction.
    REAL(DFP), INTENT(OUT), OPTIONAL :: quadratureAlpha(:)
    !! Quadrature Jacobi parameters `alpha`, one for each direction.
    REAL(DFP), INTENT(OUT), OPTIONAL :: quadratureBeta(:)
    !! Quadrature Jacobi parameters `beta`, one for each direction.
    REAL(DFP), INTENT(OUT), OPTIONAL :: quadratureLambda(:)
    !! Quadrature ultraspherical parameters, one for each direction.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: quadratureIsOrder
    !! True if the quadrature is set by order.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: quadratureIsNips
    !! True if the quadrature is set by number of points.
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isBrokenSpace
    !! True for a broken space.
  END SUBROUTINE obj_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                             Line_GetFacetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Get Facet Quadrature Points for a line
!
! The facet of a line is one of its two end points.
! The routine returns one quadrature point of weight 1 at this end point.
! The quadrature options stored in `obj` have no effect.
!
! Changes:
!   - 2026-12-16: Implement the routine
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Line/GetQuadraturePoints_test_1.F90)
!
! See also: [[Triangle_GetFacetQuadraturePoints]],
! [[Quadrangle_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Line_GetFacetQuadraturePoints(obj, quad, facetQuad, &
                                                  localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! The end point in the cell coordinates.
    !! The first row holds the coordinate and the second row the weight 1.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! One point with coordinate 0 and weight 1, in the same layout.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number of the line: 1 for the first vertex, 2 for the
    !! second vertex.
  END SUBROUTINE Line_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                         Triangle_GetFacetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Get Facet Quadrature Points for a triangle
!
! Builds the quadrature points on one edge of a reference triangle.
! It returns them in the cell coordinates and in the edge coordinates.
!
! The call goes to the quadrature options stored in `obj`.
! Those options decide the number of points and the rule.
! Set them with [[obj_Initiate]] or `Triangle_SetQuadratureOrder`.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Triangle_GetFacetQuadraturePoints_test_1.F90)
!
! See also: [[Quadrangle_GetFacetQuadraturePoints]],
! [[Triangle_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Triangle_GetFacetQuadraturePoints(obj, quad, facetQuad, &
                                                      localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the edge in the cell coordinates.
    !! The last row holds the weights.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! Quadrature points on the line `[-1, 1]`.
    !! The first row holds the coordinates and the second row the weights.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local edge number of the triangle, from 1 to 3.
  END SUBROUTINE Triangle_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                      Tetrahedron_GetFacetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Get Facet Quadrature Points for a tetrahedron
!
! Builds the quadrature points on one triangular face of a reference
! tetrahedron. It returns them in the cell coordinates and in the
! coordinates of the reference triangle.
!
! The call goes to the quadrature options stored in `obj`.
! Those options decide the number of points and the rule.
! Set them with [[obj_Initiate]] or `Tetrahedron_SetQuadratureOrder`.
! The face numbering is described in
! [[QuadratureOpt_:Tetrahedron_GetFacetQuadraturePoints]].
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Tetrahedron/Tetrahedron_GetQuadraturePoints_test_1.F90)
!
! See also: [[Triangle_GetFacetQuadraturePoints]],
! [[Tetrahedron_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Tetrahedron_GetFacetQuadraturePoints( &
    obj, quad, facetQuad, localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the face in the cell coordinates.
    !! The last row holds the weights.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! Quadrature points on the reference triangle.
    !! Rows 1 and 2 hold the coordinates and row 3 the weights.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number of the tetrahedron, from 1 to 4.
  END SUBROUTINE Tetrahedron_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                       Hexahedron_GetFacetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Get Facet Quadrature Points for a hexahedron
!
! Builds the quadrature points on one quadrilateral face of a reference
! hexahedron. It returns them in the cell coordinates and in the
! coordinates of the reference quadrangle.
!
! The call goes to the quadrature options stored in `obj`.
! Those options decide the number of points and the rule.
! Set them with [[obj_Initiate]] or `Hexahedron_SetQuadratureOrder`.
! The face numbering is described in
! [[QuadratureOpt_:Hexahedron_GetFacetQuadraturePoints]].
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Hexahedron/Hexahedron_GetQuadraturePoints_test_1.F90)
!
! See also: [[Quadrangle_GetQuadraturePoints]],
! [[Hexahedron_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Hexahedron_GetFacetQuadraturePoints( &
    obj, quad, facetQuad, localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the face in the cell coordinates.
    !! The last row holds the weights.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! Quadrature points on the reference quadrangle.
    !! Rows 1 and 2 hold the coordinates and row 3 the weights.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number of the hexahedron, from 1 to 6.
  END SUBROUTINE Hexahedron_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                     Quadrangle_GetFacetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Get Facet Quadrature Points for a quadrangle
!
! Builds the quadrature points on one edge of a reference quadrangle.
! It returns them in the cell coordinates and in the edge coordinates.
!
! The call goes to the quadrature options stored in `obj`.
! Those options decide the number of points and the rule.
! Set them with [[obj_Initiate]] or `Quadrangle_SetQuadratureOrder`.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Quadrangle_GetFacetQuadraturePoints_test_1.F90)
!
! See also: [[Triangle_GetFacetQuadraturePoints]],
! [[Quadrangle_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Quadrangle_GetFacetQuadraturePoints(obj, quad, &
                                                        facetQuad, &
                                                        localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the edge in the cell coordinates.
    !! The last row holds the weights.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! Quadrature points on the line `[-1, 1]`.
    !! The first row holds the coordinates and the second row the weights.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local edge number of the quadrangle, from 1 to 4.
  END SUBROUTINE Quadrangle_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetTotalQuadraturePoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-15
! summary: Return the configured cell quadrature point count
!
! Returns the number of quadrature points on the cell.
! The count comes from the quadrature options stored in `obj`, in
! `obj%quadOpt`.
! The routine does not build the points.
! Use the `GetQuadraturePoints` methods to get the points themselves.
!
! Returns:
!   ans : INTEGER(I4B) - number of cell quadrature points
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetTotalQuadraturePoints_test_1.F90)
!
! See also: [[obj_Initiate]], [[Line_GetQuadraturePoints]],
! [[Triangle_GetQuadraturePoints]], [[Quadrangle_GetQuadraturePoints]]

INTERFACE
  MODULE FUNCTION obj_GetTotalQuadraturePoints(obj) RESULT(ans)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    INTEGER(I4B) :: ans
    !! Number of cell quadrature points.
  END FUNCTION obj_GetTotalQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetTopologyType@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-14
! summary: Return the reference topology code
!
! Returns the topology of the reference element.
! The topology is the basic shape of the element.
! For example, a six-node triangle has the topology of a triangle.
! The code is one of the values in `TypeElemNameOpt`.
!
! Returns:
!   ans : INTEGER(I4B) - reference topology code
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetTopologyType_test_1.F90)
!
! See also: [[obj_GetTotalVertex]], [[obj_GetTotalFace]]

INTERFACE
  MODULE FUNCTION obj_GetTopologyType(obj) RESULT(ans)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    INTEGER(I4B) :: ans
    !! Reference topology code, from `TypeElemNameOpt`.
  END FUNCTION obj_GetTopologyType
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetTotalDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-14
! summary: Return the stored number of basis DOFs
!
! Returns the number of degrees of freedom (DOFs) of the basis.
! The routine only reads the stored value.
! It does not compute the count again.
! Use `SetOrder` or `SetTotalDOF` to change the stored value.
!
! Returns:
!   ans : INTEGER(I4B) - number of basis DOFs
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetTotalDOF_test_1.F90)
!
! See also: [[obj_SetOrder]], [[obj_SetTotalDOF]]

INTERFACE
  MODULE FUNCTION obj_GetTotalDOF(obj) RESULT(ans)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    INTEGER(I4B) :: ans
    !! Number of basis DOFs.
  END FUNCTION obj_GetTotalDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-12
! summary: Import basis and quadrature configuration from a TOML table
!
! Resets `obj` and then reads the basis options from a TOML table.
! The table can hold these keys.
!
! - `baseInterpolation`: the basis family. Only the first four
!   characters are kept, in upper case.
! - `baseContinuity`: the continuity. Only the first two characters are
!   kept, in upper case.
! - `ipType`: the interpolation point type. An unknown name is an error
!   in debug builds.
! - `basisType`: the basis type, one value or one per direction.
! - `alpha`, `beta` and `lambda`: the polynomial parameters.
! - `brokenSpace`: the broken-space flag. The default is false.
! - `feType`: the finite element variable type.
! - `elemType`: the element type name.
! - `quadOptName`: the name of the quadrature sub-table. The default
!   is `"quadOpt"`.
!
! A scalar `basisType`, `alpha`, `beta` or `lambda` is used for all
! three directions.
! An array sets its first three entries.
! A key that is missing keeps the default value.
!
! If `elemType` is present, it replaces the `elemType` key of the table.
! If `nsd` is present, it sets the number of spatial dimensions.
! If the table has the quadrature sub-table, the routine reads it too.
!
! The table can also hold the approximation orders.
! The routine passes them to [[obj_SetOrder]], which sets the DOF count.
!
! - `order`: the isotropic order of a Lagrange basis, one integer.
! - `anisoOrder`: the order of a Lagrange basis in each direction.
!   It replaces `order`.
! - `cellOrder`: the cell orders of a hierarchical basis.
! - `faceOrder`: the face orders of a hierarchical basis, with one inner
!   array for each face, for example `[[2], [3], [2]]`.
!   In 2D the faces are the edges of the cell.
! - `edgeOrder`: the edge orders of a hierarchical basis in 3D.
! - `cellOrient`, `faceOrient` and `edgeOrient`: the orientations, in the
!   same form as the orders.
!
! A single value is used for all directions, faces or edges.
!
! @note
! The orders need an element type, from the argument or from the table.
! If the table has no order for its basis family, the DOF count stays zero.
! The routine then also ignores the orientations.
! In this case, call [[obj_SetOrder]] after the import.
! @endnote
!
! @note
! The routine ignores an `order` that is an array or a file name.
! The table of [[FEDOF_]] uses this form for the order of each element.
! @endnote
!
! Changes:
!   - 2026-12-16: Read the orders and orientations
!   - 2026-12-23: Debug builds check the name in `ipType`
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/ImportFromToml_test_1.F90)
! - [test 3](|classes|BasisOpt/examples/ImportFromToml_test_3.F90)
!   reads the orders and orientations
! - [test 5](|classes|BasisOpt/examples/ImportFromToml_test_5.F90)
!   with an unknown name in `ipType`
!
! See also: [[obj_ImportFromToml2]], [[obj_SetOrder]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, elemType, nsd)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(toml_table), INTENT(INOUT) :: table
    !! TOML table that holds the basis options.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elemType
    !! Element type code from `TypeElemNameOpt`.
    !! If present, it replaces the `elemType` key of the table.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nsd
    !! Number of spatial dimensions.
    !! If present, it sets `nsd` of `obj`.
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-08
! summary: Import a named basis table from a TOML document
!
! Reads a TOML document from a file and imports one table of it.
! The table is the one named `tomlName`.
! Pass either `afile` or `filename` to say where the document is.
!
! The routine finds the table and then calls the table version of
! `ImportFromToml`.
! That version resets `obj` and sets `elemType` and `nsd`.
! Read [[obj_ImportFromToml1]] for the keys it reads.
!
! If `printToml` is `.TRUE.`, the routine prints the table before it
! reads the keys. The output goes to the current unit of `Display`,
! which is the screen by default.
!
! @note
! In debug builds, the routine reports an error when the file has no
! table named `tomlName`.
! @endnote
!
! Examples
!
! - [test 2](|classes|BasisOpt/examples/ImportFromToml_test_2.F90)
! - [test 4](|classes|BasisOpt/examples/ImportFromToml_test_4.F90)
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml, elemType, nsd)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    CHARACTER(*), INTENT(IN) :: tomlName
    !! Name of the table to read from the TOML document.
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! Text file that holds the TOML document.
    !! Use it instead of `filename`.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! Name of the TOML file.
    !! Use it instead of `afile`.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If `.TRUE.`, print the TOML table. The default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elemType
    !! Element type code from `TypeElemNameOpt`.
    !! If present, it replaces the `elemType` key of the table.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nsd
    !! Number of spatial dimensions.
    !! If present, it sets `nsd` of `obj`.
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetBaseInterpolation@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-16
! summary: Return the four-character basis family code
!
! Returns the family of the basis as a four-character code.
! For example, `"LAGR"` means Lagrange and `"HIER"` means hierarchical.
! The code is in upper case.
!
! Returns:
!   ans : CHARACTER(4) - basis family code
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetBaseInterpolation_test_1.F90)
!
! See also: [[obj_GetBaseContinuity]], [[obj_GetIpType]]

INTERFACE
  MODULE FUNCTION obj_GetBaseInterpolation(obj) RESULT(ans)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    CHARACTER(4) :: ans
    !! Basis family code, for example `"LAGR"` or `"HIER"`.
  END FUNCTION obj_GetBaseInterpolation
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetBaseContinuity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Return the two-character continuity code
!
! Returns the continuity of the basis as a two-character code.
! For example, `"H1"` means the basis is continuous across elements.
! The code is in upper case.
!
! Returns:
!   ans : CHARACTER(2) - continuity code
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetBaseContinuity_test_1.F90)
!
! See also: [[obj_GetBaseInterpolation]], [[obj_GetIpType]]

INTERFACE
  MODULE FUNCTION obj_GetBaseContinuity(obj) RESULT(ans)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    CHARACTER(2) :: ans
    !! Continuity code, for example `"H1"`.
  END FUNCTION obj_GetBaseContinuity
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetIpType@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Return the interpolation point type code
!
! Returns the integer code of the interpolation point type.
! The basis uses these points when it is a Lagrange basis.
! The code is one of the values in `TypeInterpolationOpt`, for example
! `TypeInterpolationOpt%Equidistance`.
!
! Returns:
!   ans : INTEGER(I4B) - interpolation point type code
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetIpType_test_1.F90)
!
! See also: [[obj_GetBaseInterpolation]], [[obj_GetBaseContinuity]]

INTERFACE
  MODULE FUNCTION obj_GetIpType(obj) RESULT(ans)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    INTEGER(I4B) :: ans
    !! Interpolation point type code, from `TypeInterpolationOpt`.
  END FUNCTION obj_GetIpType
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetCellOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-17
! summary: Copy the stored cell polynomial orders
!
! Copies the stored cell orders into `ans`.
! It returns the number of copied entries in `tsize`.
!
! @note
! The routine writes only `ans(1:tsize)`.
! `ans` must be at least that large.
! The other entries of `ans` keep their values.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetCellOrder_test_1.F90)
!
! See also: [[obj_SetCellOrder]], [[obj_GetFaceOrder]], [[obj_GetEdgeOrder]]

INTERFACE
  MODULE SUBROUTINE obj_GetCellOrder(obj, ans, tsize)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! Cell orders. Needs `SIZE(ans) >= tsize`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of entries written to `ans`, the stored cell-order count.
  END SUBROUTINE obj_GetCellOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetFaceOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-17
! summary: Copy the stored face polynomial orders
!
! Copies the stored face orders into `ans`.
! Each column holds the three orders of one face, so `nrow` is always 3.
! `ncol` is the number of faces that have stored orders.
!
! @note
! The routine writes only `ans(1:nrow, 1:ncol)`.
! `ans` must be at least that large.
! The other entries of `ans` keep their values.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetFaceOrder_test_1.F90)
!
! See also: [[obj_SetFaceOrder]], [[obj_GetCellOrder]], [[obj_GetEdgeOrder]]

INTERFACE
  MODULE SUBROUTINE obj_GetFaceOrder(obj, ans, nrow, ncol)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(INOUT) :: ans(:, :)
    !! Face orders, one column per face.
    !! Needs `SIZE(ans, 1) >= 3` and `SIZE(ans, 2) >= ncol`.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of rows written to `ans`; always 3.
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of columns written to `ans`, the stored face-order count.
  END SUBROUTINE obj_GetFaceOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetEdgeOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-17
! summary: Copy the stored edge polynomial orders
!
! Copies the stored edge orders into `ans`.
! The number of copied entries is returned in `tsize`.
! Entries of `ans` after `tsize` stay unchanged.
!
! @note
! `tsize` is zero until the edge orders are set with `SetEdgeOrder`.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetEdgeOrder_test_1.F90)
!
! See also: [[obj_SetEdgeOrder]], [[obj_GetCellOrder]],
! [[obj_GetFaceOrder]]

INTERFACE
  MODULE SUBROUTINE obj_GetEdgeOrder(obj, ans, tsize)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! Edge orders. Needs `SIZE(ans) >= tsize`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of stored edge orders, written to `ans(1:tsize)`.
  END SUBROUTINE obj_GetEdgeOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetIsBrokenSpace@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-01
! summary: Return whether the space is broken
!
! Returns the stored `isBrokenSpace` flag.
! The flag is `.FALSE.` by default.
! Set it with `Initiate` or `SetParam`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a broken space
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/GetIsBrokenSpace_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_SetParam]]

INTERFACE
  MODULE FUNCTION obj_GetIsBrokenSpace(obj) RESULT(ans)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object.
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the space is broken.
  END FUNCTION obj_GetIsBrokenSpace
END INTERFACE
!
!----------------------------------------------------------------------------
!                                          Line_GetQuadraturePoint@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-15
! summary: Get Quadrature Points for a line
!
! Fills `quad` with the cell quadrature points of the reference line.
! The rule follows the quadrature settings stored in `obj`.
! Each column of `quad` is one point.
! The first rows hold the coordinates and the last row holds the weight.
!
! @note
! Set the quadrature settings first, with `Initiate` or the
! `Line_SetQuadrature*` methods.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Line_GetQuadraturePoints_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_GetTotalQuadraturePoints]],
! [[Line_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Line_GetQuadraturePoints(obj, quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object with the quadrature settings.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Cell quadrature points of the reference line.
  END SUBROUTINE Line_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                       TriangleGetQuadraturePoint@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-15
! summary: Get Quadrature Points for a triangle
!
! Fills `quad` with the cell quadrature points of the reference
! triangle. The rule follows the quadrature settings stored in `obj`.
! Each column of `quad` is one point.
! The first rows hold the coordinates and the last row holds the weight.
!
! @note
! Set the quadrature settings first, with `Initiate` or the
! `Triangle_SetQuadrature*` methods.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Triangle/Triangle_GetQuadraturePoints_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_GetTotalQuadraturePoints]],
! [[Triangle_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Triangle_GetQuadraturePoints(obj, quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object with the quadrature settings.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Cell quadrature points of the reference triangle.
  END SUBROUTINE Triangle_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                    Tetrahedron_GetQuadraturePoint@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Get Quadrature Points for a tetrahedron
!
! Fills `quad` with the cell quadrature points of the reference
! tetrahedron. The rule follows the quadrature settings stored in `obj`.
! Each column of `quad` is one point.
! Rows 1 to 3 hold the coordinates and row 4 holds the weight.
!
! @note
! Set the quadrature settings first, with `Initiate` or the
! `Tetrahedron_SetQuadrature*` methods.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Tetrahedron/Tetrahedron_GetQuadraturePoints_test_1.F90)
!
! See also: [[obj_Initiate]], [[Tetrahedron_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Tetrahedron_GetQuadraturePoints(obj, quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object with the quadrature settings.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Cell quadrature points of the reference tetrahedron.
  END SUBROUTINE Tetrahedron_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                    Hexahedron_GetQuadraturePoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Get Quadrature Points for a hexahedron
!
! Fills `quad` with the cell quadrature points of the reference
! hexahedron. The rule follows the quadrature settings stored in `obj`.
! It is a tensor product of three line rules.
! Each column of `quad` is one point.
! Rows 1 to 3 hold the coordinates and row 4 holds the weight.
!
! @note
! Set the quadrature settings first, with `Initiate` or the
! `Hexahedron_SetQuadrature*` methods.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Hexahedron/Hexahedron_GetQuadraturePoints_test_1.F90)
!
! See also: [[obj_Initiate]], [[Hexahedron_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Hexahedron_GetQuadraturePoints(obj, quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object with the quadrature settings.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Cell quadrature points of the reference hexahedron.
  END SUBROUTINE Hexahedron_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                     QuadrangleGetQuadraturePoint@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-15
! summary: Get Quadrature Points for a quadrangle
!
! Fills `quad` with the cell quadrature points of the reference
! quadrangle. The rule follows the quadrature settings stored in `obj`.
! Each column of `quad` is one point.
! The first rows hold the coordinates and the last row holds the weight.
!
! @note
! Set the quadrature settings first, with `Initiate` or the
! `Quadrangle_SetQuadrature*` methods.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Quadrangle/Quadrangle_GetQuadraturePoints_test_1.F90)
!
! See also: [[obj_Initiate]], [[obj_GetTotalQuadraturePoints]],
! [[Quadrangle_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Quadrangle_GetQuadraturePoints(obj, quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object with the quadrature settings.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Cell quadrature points of the reference quadrangle.
  END SUBROUTINE Quadrangle_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                     LineH1LagFE_GetLocalElemShapeData@LineH1LagrangeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-15
! summary: Evaluate local cell shapes for Line H1 Lagrange
!
! Fills `elemsd` with the Lagrange shape functions on the reference line.
! The functions are evaluated at the points of `quad`.
! The routine also copies the quadrature weights into `elemsd`.
!
! It sets these arrays:
!
! 1. `elemsd%N(i, q)`, the value of function `i` at point `q`.
! 2. `elemsd%dNdXi(i, k, q)`, its reference derivative in direction `k`.
!
! The routine does not compute physical coordinates or derivatives.
! Use [[LineH1LagFE_GetGlobalElemShapeData]] for them.
!
! The order is `obj%order`. It is `obj%anisoOrder(1)` if the anisotropic
! order is set.
!
! @note
! The number of functions is `obj%GetTotalDOF()`, which must be positive.
! @endnote
!
! Changes:
!   - 2026-12-16: Use the anisotropic order
!   - 2026-12-16: Reuse the coefficients of the previous call
!
! Formula:
!   $$ N_{iq} = N_i(\xi_q), \qquad
!   (dNdXi)_{ikq} = \frac{\partial N_i}{\partial \xi_k}(\xi_q) $$
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/LineH1LagFE_GetLocalElemShapeData_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Line/GetLocalElemShapeData_test_2.F90)
! - [test 3](|classes|BasisOpt/examples/Line/GetLocalElemShapeData_test_3.F90)
!
! See also: [[Line_GetQuadraturePoints]],
! [[LineH1LagFE_GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE LineH1LagFE_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output shape data of the line cell.
    !! It holds `obj%GetTotalDOF()` functions at the points of `quad`.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the reference line.
  END SUBROUTINE LineH1LagFE_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                       Line_GetLocalFacetElemShapeData@LineH1LagrangeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-09
! summary: Evaluate local facet shapes for Line H1 Lagrange
!
! The facet of a line is one of its two end points.
! The routine evaluates the cell functions at this end point.
! The facet itself has one function, with value 1.
!
! @note
! `localFaceNumber` fixes the point, so the routine does not read `quad`
! and `facetQuad`. It uses the point of [[Line_GetFacetQuadraturePoints]].
! @endnote
!
! Changes:
!   - 2026-12-16: Implement the routine
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Line/GetLocalFacetElemShapeData_test_2.F90)
!
! See also: [[LineH1LagFE_GetLocalElemShapeData]],
! [[Line_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE LineH1LagFE_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the line cell at the end point.
    !! It holds `obj%GetTotalDOF()` functions at one point of weight 1.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the end point: one function at one point.
    !! Its `xidim` is 0, so `dNdXi` has zero size.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature point in the cell coordinates. Not read.
    TYPE(QuadraturePoint_), INTENT(IN) :: facetQuad
    !! Quadrature point in the facet coordinates. Not read.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number of the line, 1 or 2.
  END SUBROUTINE LineH1LagFE_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                    LineH1LagFE_GetGlobalElemShapeData@LineH1LagrangeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Map cell shapes to physical coordinates for Line H1 Lagrange
!
! Completes the shape data `elemsd` of a line cell in physical space.
! It uses the nodal coordinates `xij` and the geometry shape data
! `geoelemsd`. It sets the physical coordinates, the Jacobian and the
! physical derivatives of `elemsd`.
!
! If `elemsd` and `geoelemsd` have different numbers of functions, the
! routine may flip the interior functions. It does so when the cell
! orientation is active, its first entry is `-1`, and `elemsd` has more
! than three functions. Only the functions after the two vertex
! functions are flipped.
!
! @note
! Call [[LineH1LagFE_GetLocalElemShapeData]] first, for the solution
! and for the geometry. Both must use the same quadrature points.
! @endnote
!
! Examples
!
! - [test 2](|classes|BasisOpt/examples/Line/GetLocalElemShapeData_test_2.F90)
!
! See also: [[LineH1LagFE_GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE LineH1LagFE_GetGlobalElemShapeData(obj, xij, elemsd, &
                                                       geoelemsd)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoelemsd%nsd` and
    !! `SIZE(xij, 2) >= geoelemsd%nns`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry at the same quadrature points.
  END SUBROUTINE LineH1LagFE_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!            TriangleH1LagFE_GetLocalElemShapeData@TriangleH1LagrangeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-15
! summary: Evaluate local cell shapes for Triangle H1 Lagrange
!
! Fills `elemsd` with the Lagrange shape functions on the reference
! triangle. The functions are evaluated at the points of `quad`.
! The routine also copies the quadrature weights into `elemsd`.
!
! It sets these arrays:
!
! 1. `elemsd%N(i, q)`, the value of function `i` at point `q`.
! 2. `elemsd%dNdXi(i, k, q)`, its reference derivative in direction `k`.
!
! For order zero, the cell has one constant function with value one.
! Its derivatives are zero. This case serves a constant DG cell.
!
! The routine does not compute physical coordinates or derivatives.
! Use [[TriangleH1LagFE_GetGlobalElemShapeData]] for them.
!
! @note
! A triangle has one order. It is `obj%order`, or `obj%anisoOrder(1)` if
! the anisotropic order is set. The other anisotropic orders are ignored.
! @endnote
!
! Changes:
!   - 2026-10-30: Evaluate degree-zero cells directly.
!   - 2026-12-16: Use the first anisotropic order
!   - 2026-12-16: Reuse the coefficients of the previous call
!
! Formula:
!   $$ N_{iq} = N_i(\xi_q), \qquad
!   (dNdXi)_{ikq} = \frac{\partial N_i}{\partial \xi_k}(\xi_q) $$
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Triangle/TriangleH1LagFE_GetLocalElemShapeData_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Triangle/TriangleH1LagFE_GetLocalElemShapeData_test_2.F90)
! - [test 3](|classes|BasisOpt/examples/Triangle/TriangleH1LagFE_GetLocalElemShapeData_test_3.F90)
!
! See also: [[Triangle_GetQuadraturePoints]],
! [[TriangleH1LagFE_GetGlobalElemShapeData]],
! [[TriangleH1LagFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TriangleH1LagFE_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output shape data of the triangle cell.
    !! It holds `obj%GetTotalDOF()` functions at the points of `quad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points on the reference triangle.
  END SUBROUTINE TriangleH1LagFE_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!        TriangleH1LagFE_GetLocalFacetElemShapeData@TriangleH1LagrangeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-09
! summary: Evaluate local facet shapes for Triangle H1 Lagrange
!
! Evaluates the shape functions on one edge of a reference triangle.
! The routine does two things.
!
! 1. It fills `elemsd` with the cell shape functions at the points of
!    `quad`. These are the cell functions on the edge.
! 2. It fills `facetElemsd` with the line shape functions of the edge at
!    the points of `facetQuad`.
!
! The facet has `obj%order + 1` functions. It has
! `obj%anisoOrder(1) + 1` functions if the anisotropic order is set.
! The routine copies the facet quadrature weights into `facetElemsd`.
!
! @note
! The routine does not use `localFaceNumber`. The caller must build
! `quad` and `facetQuad` for the same edge, for example with
! [[Triangle_GetFacetQuadraturePoints]].
! @endnote
!
! Changes:
!   - 2026-12-16: Use the first anisotropic order
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Triangle/TriangleH1LagFE_GetLocalElemShapeData_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Triangle/TriangleH1LagFE_GetLocalElemShapeData_test_2.F90)
!
! See also: [[TriangleH1LagFE_GetLocalElemShapeData]],
! [[Triangle_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE TriangleH1LagFE_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output cell shape data at the points of `quad`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Output shape data of the edge at the points of `facetQuad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Cell quadrature points on the selected edge.
    TYPE(QuadraturePoint_), INTENT(IN) :: facetQuad
    !! Quadrature points on the edge in its own reference coordinates.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the edge. Not used by this routine.
  END SUBROUTINE TriangleH1LagFE_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!            TriangleH1LagFE_GetGlobalElemShapeData@TriangleH1LagrangeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Map cell shapes to physical coordinates for Triangle H1 Lagrange
!
! Completes the shape data `elemsd` of a triangle in physical space.
! It uses the nodal coordinates `xij` and the geometry shape data
! `geoelemsd`. It sets the physical coordinates, the Jacobian and the
! physical derivatives of `elemsd`.
!
! The routine may also flip the edge functions of `elemsd`. It does so
! when all three conditions hold.
!
! 1. `elemsd` and `geoelemsd` have different numbers of functions.
! 2. The order of `obj` is above 2.
! 3. The edge orientation is active for `obj`.
!
! Then, for each edge with orientation `-1`, it reverses the order of the
! interior functions of that edge. These are the functions after the three
! vertex functions.
!
! @note
! Call [[TriangleH1LagFE_GetLocalElemShapeData]] first, for the solution
! and for the geometry. Both must use the same quadrature points.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Triangle/TriangleH1LagFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[TriangleH1LagFE_GetLocalElemShapeData]],
! [[TriangleH1LagFE_GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TriangleH1LagFE_GetGlobalElemShapeData(obj, xij, elemsd, &
                                                           geoelemsd)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoelemsd%nsd` and
    !! `SIZE(xij, 2) >= geoelemsd%nns`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry at the same quadrature points.
  END SUBROUTINE TriangleH1LagFE_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                     TriangleH1LagFE_GetGlobalFacetElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Map facet shapes and compute normals for Triangle H1 Lagrange
!
! Completes the shape data of one edge of a triangle in physical space.
! It maps the cell data and the edge data, and computes the edge normal.
!
! 1. It maps `elemsd` as [[TriangleH1LagFE_GetGlobalElemShapeData]]
!    does, using `geoElemsd`.
! 2. It takes the two end nodes of edge `localFaceNumber` from `xij`.
! 3. It sets the physical coordinates, the Jacobian and the physical
!    derivatives of `facetElemsd` from `geoFacetElemsd`.
! 4. It computes the normal vectors of `facetElemsd`.
! 5. If the edge orientation is `-1`, it reverses the interior functions
!    of `facetElemsd`. These are the functions after the first two.
!    This happens only if the edge orientation is active for `obj` and
!    `facetElemsd` has more than three functions.
!
! @note
! The geometry edge must be linear, so `geoFacetElemsd` must hold two
! functions. Debug builds check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Triangle/TriangleH1LagFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[TriangleH1LagFE_GetGlobalElemShapeData]],
! [[TriangleH1LagFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TriangleH1LagFE_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution cell at the points of the edge.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the solution on the edge.
    !! On input it holds the local shapes of the edge.
    !! On output it also holds the physical data and the normals.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Local shape data of the geometry cell at the same points as `elemsd`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Local shape data of the geometry edge, with two functions.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoFacetElemsd%nsd` and
    !! `SIZE(xij, 2) >= geoElemsd%nns`.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the edge, from 1 to 3.
  END SUBROUTINE TriangleH1LagFE_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!         QuadrangleH1LagFE_GetLocalElemShapeData@QuadrangleH1LagrangeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Evaluate local cell shapes for Quadrangle H1 Lagrange
!
! Fills `elemsd` with the Lagrange shape functions on the reference
! quadrangle. The functions are evaluated at the points of `quad`.
! The routine also copies the quadrature weights into `elemsd`.
!
! It sets these arrays:
!
! 1. `elemsd%N(i, q)`, the value of function `i` at point `q`.
! 2. `elemsd%dNdXi(i, k, q)`, its reference derivative in direction `k`.
!
! For order zero, the cell has one constant function with value one.
! Its derivatives are zero. This case serves a constant DG cell.
!
! The routine does not compute physical coordinates or derivatives.
! Use [[QuadrangleH1LagFE_GetGlobalElemShapeData]] for them.
!
! The order is `obj%order` in both directions. If the anisotropic order
! is set, it is `obj%anisoOrder(1)` in x and `obj%anisoOrder(2)` in y.
! The functions follow the nodes. The 4 vertices come first, then the
! nodes inside each edge, then the nodes inside the cell.
!
! Changes:
!   - 2026-10-30: Evaluate degree-zero cells directly.
!   - 2026-12-16: Support a different order in each direction
!   - 2026-12-16: Reuse the coefficients of the previous call
!
! Formula:
!   $$ N_{iq} = N_i(\xi_q), \qquad
!   (dNdXi)_{ikq} = \frac{\partial N_i}{\partial \xi_k}(\xi_q) $$
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Quadrangle/QuadrangleH1LagFE_GetLocalElemShapeData_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Quadrangle/QuadrangleH1LagFE_GetLocalElemShapeData_test_2.F90)
! - [test 3](|classes|BasisOpt/examples/Quadrangle/QuadrangleH1LagFE_GetLocalElemShapeData_test_3.F90)
!
! See also: [[Quadrangle_GetQuadraturePoints]],
! [[QuadrangleH1LagFE_GetGlobalElemShapeData]],
! [[QuadrangleH1LagFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE QuadrangleH1LagFE_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output shape data of the quadrangle cell.
    !! It holds `obj%GetTotalDOF()` functions at the points of `quad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points on the reference quadrangle.
  END SUBROUTINE QuadrangleH1LagFE_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!    QuadrangleH1LagFE_GetLocalFacetElemShapeData@QuadrangleH1LagrangeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-09
! summary: Evaluate local facet shapes for Quadrangle H1 Lagrange
!
! Evaluates the shape functions on one edge of a reference quadrangle.
! The routine does two things.
!
! 1. It fills `elemsd` with the cell shape functions at the points of
!    `quad`. These are the cell functions on the edge.
! 2. It fills `facetElemsd` with the line shape functions of the edge at
!    the points of `facetQuad`.
!
! The facet has `obj%order + 1` functions. If the anisotropic order is
! set, edges 1 and 3 have `obj%anisoOrder(1) + 1` functions, and edges 2
! and 4 have `obj%anisoOrder(2) + 1`.
! The routine copies the facet quadrature weights into `facetElemsd`.
!
! @note
! The caller must build `quad` and `facetQuad` for the edge
! `localFaceNumber`, for example with
! [[Quadrangle_GetFacetQuadraturePoints]].
! @endnote
!
! Changes:
!   - 2026-12-16: Use the anisotropic order of the edge
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Quadrangle/QuadrangleH1LagFE_GetLocalElemShapeData_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Quadrangle/QuadrangleH1LagFE_GetLocalElemShapeData_test_2.F90)
!
! See also: [[QuadrangleH1LagFE_GetLocalElemShapeData]],
! [[Quadrangle_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE QuadrangleH1LagFE_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output cell shape data at the points of `quad`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Output shape data of the edge at the points of `facetQuad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Cell quadrature points on the selected edge.
    TYPE(QuadraturePoint_), INTENT(IN) :: facetQuad
    !! Quadrature points on the edge in its own reference coordinates.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the edge, from 1 to 4.
    !! It selects the order of the edge if the anisotropic order is set.
  END SUBROUTINE QuadrangleH1LagFE_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!        QuadrangleH1LagFE_GetGlobalElemShapeData@QuadrangleH1LagrangeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Map cell shapes to physical coordinates for Quadrangle H1 Lagrange
!
! Completes the shape data `elemsd` of a quadrangle in physical space.
! It uses the nodal coordinates `xij` and the geometry shape data
! `geoelemsd`. It sets the physical coordinates, the Jacobian and the
! physical derivatives of `elemsd`.
!
! The routine may also flip the edge functions of `elemsd`. It does so
! when all three conditions hold.
!
! 1. `elemsd` and `geoelemsd` have different numbers of functions.
! 2. The order of `obj` is above 2. If the anisotropic order is set, one
!    direction must be above 2 and none may be zero.
! 3. The edge orientation is active for `obj`.
!
! Then, for each edge with orientation `-1`, it reverses the order of the
! interior functions of that edge. These are the functions after the four
! vertex functions.
!
! @note
! Call [[QuadrangleH1LagFE_GetLocalElemShapeData]] first, for the solution
! and for the geometry. Both must use the same quadrature points.
! @endnote
!
! Changes:
!   - 2026-12-16: Use the anisotropic orders
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Quadrangle/QuadrangleH1LagFE_GetLocalElemShapeData_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Quadrangle/QuadrangleH1LagFE_GetLocalElemShapeData_test_2.F90)
!
! See also: [[QuadrangleH1LagFE_GetLocalElemShapeData]],
! [[QuadrangleH1LagFE_GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE QuadrangleH1LagFE_GetGlobalElemShapeData(obj, &
                                                             xij, elemsd, &
                                                             geoelemsd)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoelemsd%nsd` and
    !! `SIZE(xij, 2) >= geoelemsd%nns`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry at the same quadrature points.
  END SUBROUTINE QuadrangleH1LagFE_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                     QuadrangleH1LagFE_GetGlobalFacetElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Map facet shapes and compute normals for Quadrangle H1 Lagrange
!
! Completes the shape data of one edge of a quadrangle in physical space.
! It maps the cell data and the edge data, and computes the edge normal.
!
! 1. It maps `elemsd` as [[QuadrangleH1LagFE_GetGlobalElemShapeData]]
!    does, using `geoElemsd`.
! 2. It takes the two end nodes of edge `localFaceNumber` from `xij`.
! 3. It sets the physical coordinates, the Jacobian and the physical
!    derivatives of `facetElemsd` from `geoFacetElemsd`.
! 4. It computes the normal vectors of `facetElemsd`.
! 5. If the edge orientation is `-1`, it reverses the interior functions
!    of `facetElemsd`. These are the functions after the first two.
!    This happens only if the edge orientation is active for `obj` and
!    `facetElemsd` has more than three functions.
!
! @note
! The geometry edge must be linear, so `geoFacetElemsd` must hold two
! functions. Debug builds check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Quadrangle/QuadrangleH1LagFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[QuadrangleH1LagFE_GetGlobalElemShapeData]],
! [[QuadrangleH1LagFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE QuadrangleH1LagFE_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution cell at the points of the edge.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the solution on the edge.
    !! On input it holds the local shapes of the edge.
    !! On output it also holds the physical data and the normals.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Local shape data of the geometry cell at the same points as `elemsd`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Local shape data of the geometry edge, with two functions.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoFacetElemsd%nsd` and
    !! `SIZE(xij, 2) >= geoElemsd%nns`.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the edge, from 1 to 4.
  END SUBROUTINE QuadrangleH1LagFE_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                     LineH1HieFE_GetLocalElemShapeData@LineH1HierangeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-15
! summary: Evaluate local cell shapes for Line H1 hierarchical
!
! Fills `elemsd` with the hierarchical shape functions on the reference
! line. The functions are evaluated at the points of `quad`.
! The routine also copies the quadrature weights into `elemsd`.
!
! It sets these arrays:
!
! 1. `elemsd%N(i, q)`, the value of function `i` at point `q`.
! 2. `elemsd%dNdXi(i, k, q)`, its reference derivative in direction `k`.
!
! The basis uses the cell order `obj%cellOrder(1)` and the cell
! orientation `obj%cellOrient(1)`.
! The routine does not compute physical coordinates or derivatives.
! Use [[LineH1HieFE_GetGlobalElemShapeData]] for them.
!
! @note
! The number of functions is `obj%GetTotalDOF()`, which must be positive.
! @endnote
!
! Formula:
!   $$ N_{iq} = N_i(\xi_q), \qquad
!   (dNdXi)_{ikq} = \frac{\partial N_i}{\partial \xi_k}(\xi_q) $$
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Line/GetLocalElemShapeData_test_1.F90)
!
! See also: [[Line_GetQuadraturePoints]],
! [[LineH1HieFE_GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE LineH1HieFE_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output shape data of the line cell.
    !! It holds `obj%GetTotalDOF()` functions at the points of `quad`.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the reference line.
  END SUBROUTINE LineH1HieFE_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                       Line_GetLocalFacetElemShapeData@LineH1HierangeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-09
! summary: Evaluate local facet shapes for Line H1 hierarchical
!
! The facet of a line is one of its two end points.
! The routine evaluates the cell functions at this end point.
! The facet itself has one function, with value 1.
!
! @note
! `localFaceNumber` fixes the point, so the routine does not read `quad`
! and `facetQuad`. It uses the point of [[Line_GetFacetQuadraturePoints]].
! @endnote
!
! Changes:
!   - 2026-12-16: Implement the routine
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Line/GetLocalFacetElemShapeData_test_1.F90)
!
! See also: [[LineH1HieFE_GetLocalElemShapeData]],
! [[Line_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE LineH1HieFE_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the line cell at the end point.
    !! It holds `obj%GetTotalDOF()` functions at one point of weight 1.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the end point: one function at one point.
    !! Its `xidim` is 0, so `dNdXi` has zero size.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature point in the cell coordinates. Not read.
    TYPE(QuadraturePoint_), INTENT(IN) :: facetQuad
    !! Quadrature point in the facet coordinates. Not read.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number of the line, 1 or 2.
  END SUBROUTINE LineH1HieFE_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                    LineH1HieFE_GetGlobalElemShapeData@LineH1HierangeMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Map cell shapes to physical coordinates for Line H1 hierarchical
!
! Completes the shape data `elemsd` of a line cell in physical space.
! It uses the nodal coordinates `xij` and the geometry shape data
! `geoelemsd`. It sets the physical coordinates, the Jacobian and the
! physical derivatives of `elemsd`.
!
! @note
! Call [[LineH1HieFE_GetLocalElemShapeData]] first, for the solution
! and for the geometry. Both must use the same quadrature points.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Line/GetLocalElemShapeData_test_1.F90)
!
! See also: [[LineH1HieFE_GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE LineH1HieFE_GetGlobalElemShapeData(obj, xij, elemsd, &
                                                       geoelemsd)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoelemsd%nsd` and
    !! `SIZE(xij, 2) >= geoelemsd%nns`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry at the same quadrature points.
  END SUBROUTINE LineH1HieFE_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!         TriangleH1HieFE_GetLocalElemShapeData@TriangleH1HierarchicalMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Evaluate local cell shapes for Triangle H1 hierarchical
!
! Fills `elemsd` with the hierarchical shape functions on the reference
! triangle. The functions are evaluated at the points of `quad`.
! The routine also copies the quadrature weights into `elemsd`.
!
! It sets these arrays:
!
! 1. `elemsd%N(i, q)`, the value of function `i` at point `q`.
! 2. `elemsd%dNdXi(i, k, q)`, its reference derivative in direction `k`.
!
! The basis uses the cell order `obj%cellOrder(1)`, the three edge orders
! and orientations, and the face orientation `obj%cellOrient`.
! The routine does not compute physical coordinates or derivatives.
! Use [[TriangleH1HieFE_GetGlobalElemShapeData]] for them.
!
! Formula:
!   $$ N_{iq} = N_i(\xi_q), \qquad
!   (dNdXi)_{ikq} = \frac{\partial N_i}{\partial \xi_k}(\xi_q) $$
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Triangle/TriangleH1HieFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[Triangle_GetQuadraturePoints]],
! [[TriangleH1HieFE_GetGlobalElemShapeData]],
! [[TriangleH1HieFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TriangleH1HieFE_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output shape data of the triangle cell.
    !! It holds `obj%GetTotalDOF()` functions at the points of `quad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points on the reference triangle.
  END SUBROUTINE TriangleH1HieFE_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!    TriangleH1HieFE_GetLocalFacetElemShapeData@TriangleH1HierarchicalMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-09
! summary: Evaluate local facet shapes for Triangle H1 hierarchical
!
! Fills `elemsd` with the cell shapes at the points of `quad`.
! Fills `facetElemsd` with the hierarchical line shapes of one face at the
! points of `facetQuad`.
!
! The routine does these steps.
!
! 1. It fills `elemsd` as [[TriangleH1HieFE_GetLocalElemShapeData]] does.
! 2. It allocates `facetElemsd` with `obj%faceOrder(1, localFaceNumber) + 1`
!    functions. Its reference dimension is one less than the cell.
! 3. It copies the weights of `facetQuad` into `facetElemsd`.
! 4. It sets `facetElemsd%N` and `facetElemsd%dNdXi` from the line basis
!    of order `obj%faceOrder(1, localFaceNumber)`.
!
! `quad` holds the cell reference points that lie on the face.
! `facetQuad` holds the points of the face in its own reference coordinates.
! Use [[Triangle_GetFacetQuadraturePoints]] to get both.
!
! The line basis uses the face orientation
! `obj%faceOrient(1, localFaceNumber)`. The functions in `facetElemsd`
! thus equal the cell functions of the face at the same points.
!
! Changes:
!   - 2026-12-16: Use the face orientation
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Triangle/TriangleH1HieFE_GetLocalElemShapeData_test_1.F90)
!   calls the local and global, cell and facet routines in turn
! - [test 2](|classes|BasisOpt/examples/Triangle/TriangleH1HieFE_GetLocalFacetElemShapeData_test_1.F90)
!   compares the facet and cell functions for both orientations
!
! See also: [[TriangleH1HieFE_GetLocalElemShapeData]],
! [[TriangleH1HieFE_GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TriangleH1HieFE_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output cell shape data at the points of `quad`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Output facet shape data at the points of `facetQuad`.
    !! It holds `obj%faceOrder(1, localFaceNumber) + 1` functions.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Cell reference points that lie on the face.
    TYPE(QuadraturePoint_), INTENT(IN) :: facetQuad
    !! Quadrature points of the face in its own reference coordinates.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, from 1 to 3.
  END SUBROUTINE TriangleH1HieFE_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!   TriangleH1HieFE_GetGlobalElemShapeData@TriangleH1HierarchicalMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Map cell shapes to physical coordinates for Triangle H1
!   hierarchical
!
! Computes the physical data of `elemsd`. This covers the physical
! coordinates, the Jacobian and the physical derivatives.
!
! The routine takes the geometry nodes from `xij`. It takes the geometry
! shape functions from `geoelemsd`. It uses the first `geoelemsd%nns`
! columns of `xij`.
!
! Call [[TriangleH1HieFE_GetLocalElemShapeData]] first. Do this once for
! the solution and once for the geometry. Use the same quadrature points
! for both.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Triangle/TriangleH1HieFE_GetLocalElemShapeData_test_1.F90)
!   calls the local and global, cell and facet routines in turn
!
! See also: [[TriangleH1HieFE_GetLocalElemShapeData]],
! [[TriangleH1HieFE_GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TriangleH1HieFE_GetGlobalElemShapeData(obj, xij, elemsd, &
                                                           geoelemsd)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical coordinates of the geometry nodes.
    !! Column `j` holds node `j`. It needs at least `geoelemsd%nsd` rows
    !! and `geoelemsd%nns` columns.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Solution cell shape data. It holds the local shapes on input.
    !! On output it also holds the physical data.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry at the same quadrature points.
  END SUBROUTINE TriangleH1HieFE_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                      TriangleH1HieFE_GetGlobalFacetElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Map facet shapes and compute normals for Triangle H1 hierarchical
!
! Computes the physical data of `elemsd` and `facetElemsd`. It also
! computes the normal vectors of the face.
!
! The routine does these steps.
!
! 1. It maps `elemsd` as [[TriangleH1HieFE_GetGlobalElemShapeData]] does.
! 2. It takes the two end nodes of the face from `xij`.
! 3. It maps `facetElemsd` with these nodes and `geoFacetElemsd`.
! 4. It computes the normal vectors in `facetElemsd`.
!
! Call [[TriangleH1HieFE_GetLocalFacetElemShapeData]] first. Do this once
! for the solution and once for the geometry.
!
! @note
! The geometry of the face must be a straight line with two nodes.
! A debug build stops when `geoFacetElemsd%nns` is not 2.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Triangle/TriangleH1HieFE_GetLocalElemShapeData_test_1.F90)
!   calls the local and global, cell and facet routines in turn
!
! See also: [[TriangleH1HieFE_GetLocalFacetElemShapeData]],
! [[TriangleH1HieFE_GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TriangleH1HieFE_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Solution cell shape data. It holds the local shapes on input.
    !! On output it also holds the physical data.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Solution facet shape data. It holds the local shapes on input.
    !! On output it also holds the physical data and the normals.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Local cell shape data of the geometry at the same quadrature points.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Local facet shape data of the geometry. It has two nodes.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical coordinates of the geometry nodes.
    !! Column `j` holds node `j`. It needs at least `geoElemsd%nsd` rows
    !! and `geoElemsd%nns` columns.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, from 1 to 3.
  END SUBROUTINE TriangleH1HieFE_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!     QuadrangleH1HieFE_GetLocalElemShapeData@QuadrangleH1HierarchicalMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Evaluate local cell shapes for Quadrangle H1 hierarchical
!
! Fills `elemsd` with the hierarchical shape functions on the reference
! quadrangle. The functions are evaluated at the points of `quad`.
! The routine also copies the quadrature weights into `elemsd`.
!
! It sets these arrays:
!
! 1. `elemsd%N(i, q)`, the value of function `i` at point `q`.
! 2. `elemsd%dNdXi(i, k, q)`, its reference derivative in direction `k`.
!
! The basis uses the cell orders `obj%cellOrder(1:2)`, the four edge orders
! and orientations, and the cell orientation `obj%cellOrient`.
! The routine does not compute physical coordinates or derivatives.
! Use [[QuadrangleH1HieFE_GetGlobalElemShapeData]] for them.
!
! Formula:
!   $$ N_{iq} = N_i(\xi_q), \qquad
!   (dNdXi)_{ikq} = \frac{\partial N_i}{\partial \xi_k}(\xi_q) $$
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Quadrangle/QuadrangleH1HieFE_GetLocalElemShapeData_test_1.F90)
!   calls the local and global, cell and facet routines in turn
!
! See also: [[Quadrangle_GetQuadraturePoints]],
! [[QuadrangleH1HieFE_GetGlobalElemShapeData]],
! [[QuadrangleH1HieFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE QuadrangleH1HieFE_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output shape data of the quadrangle cell.
    !! It holds `obj%GetTotalDOF()` functions at the points of `quad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points on the reference quadrangle.
  END SUBROUTINE QuadrangleH1HieFE_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!QuadrangleH1HieFE_GetLocalFacetElemShapeData@QuadrangleH1HierarchicalMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-09
! summary: Evaluate local facet shapes for Quadrangle H1 hierarchical
!
! Fills `elemsd` with the cell shapes at the points of `quad`.
! Fills `facetElemsd` with the hierarchical line shapes of one face at the
! points of `facetQuad`.
!
! The routine does these steps.
!
! 1. It fills `elemsd` as [[QuadrangleH1HieFE_GetLocalElemShapeData]] does.
! 2. It allocates `facetElemsd` with `obj%faceOrder(1, localFaceNumber) + 1`
!    functions. Its reference dimension is one less than the cell.
! 3. It copies the weights of `facetQuad` into `facetElemsd`.
! 4. It sets `facetElemsd%N` and `facetElemsd%dNdXi` from the line basis
!    of order `obj%faceOrder(1, localFaceNumber)`.
!
! `quad` holds the cell reference points that lie on the face.
! `facetQuad` holds the points of the face in its own reference coordinates.
! Use [[Quadrangle_GetFacetQuadraturePoints]] to get both.
!
! @note
! This routine evaluates the line basis with the orientation
! `obj%faceOrient(1, localFaceNumber)`.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Quadrangle/QuadrangleH1HieFE_GetLocalElemShapeData_test_1.F90)
!   calls the local and global, cell and facet routines in turn
!
! See also: [[QuadrangleH1HieFE_GetLocalElemShapeData]],
! [[QuadrangleH1HieFE_GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE QuadrangleH1HieFE_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output cell shape data at the points of `quad`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Output facet shape data at the points of `facetQuad`.
    !! It holds `obj%faceOrder(1, localFaceNumber) + 1` functions.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Cell reference points that lie on the face.
    TYPE(QuadraturePoint_), INTENT(IN) :: facetQuad
    !! Quadrature points of the face in its own reference coordinates.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, from 1 to 4.
  END SUBROUTINE QuadrangleH1HieFE_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!   QuadrangleH1HieFE_GetGlobalElemShapeData@QuadrangleH1HierarchicalMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Map cell shapes to physical coordinates for Quadrangle H1
!   hierarchical
!
! Computes the physical data of `elemsd`. This covers the physical
! coordinates, the Jacobian and the physical derivatives.
!
! The routine takes the geometry nodes from `xij`. It takes the geometry
! shape functions from `geoelemsd`. It uses the first `geoelemsd%nns`
! columns of `xij`.
!
! Call [[QuadrangleH1HieFE_GetLocalElemShapeData]] first. Do this once for
! the solution and once for the geometry. Use the same quadrature points
! for both.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Quadrangle/QuadrangleH1HieFE_GetLocalElemShapeData_test_1.F90)
!   calls the local and global, cell and facet routines in turn
!
! See also: [[QuadrangleH1HieFE_GetLocalElemShapeData]],
! [[QuadrangleH1HieFE_GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE QuadrangleH1HieFE_GetGlobalElemShapeData(obj, &
                                                             xij, elemsd, &
                                                             geoelemsd)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical coordinates of the geometry nodes.
    !! Column `j` holds node `j`. It needs at least `geoelemsd%nsd` rows
    !! and `geoelemsd%nns` columns.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Solution cell shape data. It holds the local shapes on input.
    !! On output it also holds the physical data.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry at the same quadrature points.
  END SUBROUTINE QuadrangleH1HieFE_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                   QuadrangleH1HieFE_GetGlobalFacetElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Map facet shapes and compute normals for Quadrangle H1 hierarchical
!
! Computes the physical data of `elemsd` and `facetElemsd`. It also
! computes the normal vectors of the face.
!
! The routine does these steps.
!
! 1. It maps `elemsd` as [[QuadrangleH1HieFE_GetGlobalElemShapeData]] does.
! 2. It takes the two end nodes of the face from `xij`.
! 3. It maps `facetElemsd` with these nodes and `geoFacetElemsd`.
! 4. It computes the normal vectors in `facetElemsd`.
!
! Call [[QuadrangleH1HieFE_GetLocalFacetElemShapeData]] first. Do this once
! for the solution and once for the geometry.
!
! @note
! The geometry of the face must be a straight line with two nodes.
! A debug build stops when `geoFacetElemsd%nns` is not 2.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Quadrangle/QuadrangleH1HieFE_GetLocalElemShapeData_test_1.F90)
!   calls the local and global, cell and facet routines in turn
!
! See also: [[QuadrangleH1HieFE_GetLocalFacetElemShapeData]],
! [[QuadrangleH1HieFE_GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE QuadrangleH1HieFE_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Solution cell shape data. It holds the local shapes on input.
    !! On output it also holds the physical data.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Solution facet shape data. It holds the local shapes on input.
    !! On output it also holds the physical data and the normals.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Local cell shape data of the geometry at the same quadrature points.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Local facet shape data of the geometry. It has two nodes.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical coordinates of the geometry nodes.
    !! Column `j` holds node `j`. It needs at least `geoElemsd%nsd` rows
    !! and `geoElemsd%nns` columns.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, from 1 to 4.
  END SUBROUTINE QuadrangleH1HieFE_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!   TetrahedronH1LagFE_GetLocalElemShapeData@TetrahedronH1LagrangeFEMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Evaluate local cell shapes for Tetrahedron H1 Lagrange
!
! Fills `elemsd` with the Lagrange shape functions on the reference
! tetrahedron. The functions are evaluated at the points of `quad`.
! The routine also copies the quadrature weights into `elemsd`.
!
! It sets these arrays:
!
! 1. `elemsd%N(i, q)`, the value of function `i` at point `q`.
! 2. `elemsd%dNdXi(i, k, q)`, its reference derivative in direction `k`.
!
! The functions follow the VEFC order of the interpolation points: four
! vertex functions, then the edge, face and cell functions. The edges are
! 1-2, 1-3, 1-4, 2-3, 2-4 and 3-4.
!
! For order zero, the cell has one constant function with value one.
! Its derivatives are zero. This case serves a constant DG cell.
!
! The routine does not compute physical coordinates or derivatives.
! Use [[TetrahedronH1LagFE_GetGlobalElemShapeData]] for them.
!
! @note
! A tetrahedron has one order. It is `obj%order`, or `obj%anisoOrder(1)`
! if the anisotropic order is set. The other anisotropic orders are
! ignored.
! @endnote
!
! Formula:
!   $$ N_{iq} = N_i(\xi_q), \qquad
!   (dNdXi)_{ikq} = \frac{\partial N_i}{\partial \xi_k}(\xi_q) $$
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Tetrahedron/TetrahedronH1LagFE_GetLocalElemShapeData_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Tetrahedron/TetrahedronH1LagFE_GetLocalElemShapeData_test_2.F90)
!
! See also: [[Tetrahedron_GetQuadraturePoints]],
! [[TetrahedronH1LagFE_GetGlobalElemShapeData]],
! [[TetrahedronH1LagFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TetrahedronH1LagFE_GetLocalElemShapeData(obj, elemsd, &
                                                             quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output shape data of the tetrahedron cell.
    !! It holds `obj%GetTotalDOF()` functions at the points of `quad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points on the reference tetrahedron.
  END SUBROUTINE TetrahedronH1LagFE_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                         TetrahedronH1LagFE_GetLocalFacetElemShapeData@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Evaluate local facet shapes for Tetrahedron H1 Lagrange
!
! Evaluates the shape functions on one face of a reference tetrahedron.
! The routine does two things.
!
! 1. It fills `elemsd` with the cell shape functions at the points of
!    `quad`. These are the cell functions on the face.
! 2. It fills `facetElemsd` with the triangle shape functions of the face
!    at the points of `facetQuad`.
!
! The face has `(p + 1)(p + 2) / 2` functions, where `p` is the order of
! the cell. Local vertex `k` of the face is vertex `k` of the reference
! triangle of the same domain. The routine copies the facet quadrature
! weights into `facetElemsd`.
!
! @note
! The routine does not use `localFaceNumber`. The caller must build
! `quad` and `facetQuad` for the same face, for example with
! [[Tetrahedron_GetFacetQuadraturePoints]].
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Tetrahedron/TetrahedronH1LagFE_GetLocalFacetElemShapeData_test_1.F90)
!
! See also: [[TetrahedronH1LagFE_GetLocalElemShapeData]],
! [[Tetrahedron_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE TetrahedronH1LagFE_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output cell shape data at the points of `quad`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Output shape data of the face at the points of `facetQuad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Cell quadrature points on the selected face.
    TYPE(QuadraturePoint_), INTENT(IN) :: facetQuad
    !! Quadrature points on the face in its own reference coordinates.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the face. Not used by this routine.
  END SUBROUTINE TetrahedronH1LagFE_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!   TetrahedronH1LagFE_GetGlobalElemShapeData@TetrahedronH1LagrangeFEMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Map cell shapes to physical coordinates for Tetrahedron H1 Lagrange
!
! Completes the shape data `elemsd` of a tetrahedron in physical space.
! It uses the nodal coordinates `xij` and the geometry shape data
! `geoelemsd`. It sets the physical coordinates, the Jacobian and the
! physical derivatives of `elemsd`.
!
! The routine may also reorder the edge and face functions of `elemsd`,
! so that they follow the global DOFs. It does so only if `elemsd` and
! `geoelemsd` have different numbers of functions and the order of `obj`
! is above 2.
!
! 1. If the edge orientation is active, it reverses the interior
!    functions of each edge with orientation `-1`.
! 2. If the order is above 3 and the face orientation is active, it
!    reorders the interior functions of each face by
!    [[TetrahedronH1LagFE_GetFacePermutation]].
!
! Changes:
!   - 2026-12-17: Reorders the face functions from order 4 on.
!
! @note
! Call [[TetrahedronH1LagFE_GetLocalElemShapeData]] first, for the
! solution and for the geometry. Both must use the same quadrature
! points.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Tetrahedron/TetrahedronH1LagFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[TetrahedronH1LagFE_GetLocalElemShapeData]],
! [[TetrahedronH1LagFE_GetGlobalFacetElemShapeData]],
! [[TetrahedronH1LagFE_GetFacePermutation]]

INTERFACE
  MODULE SUBROUTINE TetrahedronH1LagFE_GetGlobalElemShapeData( &
    obj, xij, elemsd, geoelemsd)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoelemsd%nsd` and
    !! `SIZE(xij, 2) >= geoelemsd%nns`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry at the same quadrature points.
  END SUBROUTINE TetrahedronH1LagFE_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                        TetrahedronH1LagFE_GetGlobalFacetElemShapeData@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Map facet shapes and compute normals for Tetrahedron H1 Lagrange
!
! Completes the shape data of one face of a tetrahedron in physical
! space. It maps the cell data and the face data, and computes the face
! normal.
!
! 1. It maps `elemsd` as [[TetrahedronH1LagFE_GetGlobalElemShapeData]]
!    does, using `geoElemsd`.
! 2. It takes the three vertices of face `localFaceNumber` from `xij`.
!    The faces are `[1,3,2]`, `[1,2,4]`, `[1,4,3]` and `[2,3,4]`, so the
!    normal points out of a positively oriented cell.
! 3. It sets the physical coordinates, the Jacobian and the physical
!    derivatives of `facetElemsd` from `geoFacetElemsd`.
! 4. It computes the normal vectors of `facetElemsd`.
! 5. It reorders the functions of `facetElemsd`, as step 1 does for the
!    cell, so that face function `k` belongs to facet DOF `k` of
!    `GetFacetConnectivity`. It reverses the functions of a face edge
!    that runs against its global direction
!    ([[TetrahedronH1LagFE_GetFacetEdgeOrient]]), and permutes the interior
!    functions of the face ([[TetrahedronH1LagFE_GetFacePermutation]]).
!    Nothing changes below order 3, or if `geoFacetElemsd` has as many
!    functions as `facetElemsd`.
!
! @note
! The geometry face must be linear, so `geoFacetElemsd` must hold three
! functions. Debug builds check this.
! @endnote
!
! Changes:
!   - 2026-12-22: Step 5. Before, the face functions kept the local order
!     of the face, so for order 3 and above they did not match the facet
!     DOFs.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Tetrahedron/TetrahedronH1LagFE_GetGlobalElemShapeData_test_1.F90)
! - [test 4](|classes|FEDOF/examples/GetFacetConnectivity_test_4.F90)
!   face function `k` belongs to facet DOF `k`, up to order 4
!
! See also: [[TetrahedronH1LagFE_GetGlobalElemShapeData]],
! [[TetrahedronH1LagFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TetrahedronH1LagFE_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution cell at the points of the face.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the solution on the face.
    !! On input it holds the local shapes of the face.
    !! On output it also holds the physical data and the normals.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Local shape data of the geometry cell at the same points as `elemsd`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Local shape data of the geometry face, with three functions.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoFacetElemsd%nsd` and
    !! `SIZE(xij, 2) >= geoElemsd%nns`.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the face, from 1 to 4.
  END SUBROUTINE TetrahedronH1LagFE_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                               TetrahedronH1LagFE_GetEdgeElemShapeData@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Evaluate line shapes on one edge for Tetrahedron H1 Lagrange
!
! Fills `elemsd` with the Lagrange line basis of the cell order on the
! straight segment from `xij(:, 1)` to `xij(:, 2)`. The routine uses it to
! project boundary data on an edge of a tetrahedron.
!
! The routine does these steps.
!
! 1. It gets the line quadrature points of the quadrature options of the
!    cell. They lie on the first edge of the reference tetrahedron.
! 2. It evaluates the Lagrange line basis of the cell order at these
!    points. The interpolation points use the `"VEFC"` layout: the two
!    end points first, then the interior points from `xij(:, 1)` to
!    `xij(:, 2)`.
! 3. If `localEdgeNumber` is present and the edge orientation of the cell
!    is `-1`, it reverses the order of the interior functions. The
!    functions then follow the global DOFs of the edge.
! 4. It sets the physical coordinates `coord`, the Jacobian `js` and the
!    weights `ws` of `elemsd`. The thickness is one.
!
! @note
! The routine sets `N`, `coord`, `js`, `ws` and `thickness` of `elemsd`.
! It does not set the derivatives.
! The order must be at least one. Debug builds check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Tetrahedron/TetrahedronH1LagFE_GetEdgeElemShapeData_test_1.F90)
!
! See also: [[TetrahedronH1LagFE_GetLocalFacetElemShapeData]],
! [[Tetrahedron_FixOrientOfNptrs]]

INTERFACE
  MODULE SUBROUTINE TetrahedronH1LagFE_GetEdgeElemShapeData( &
    obj, elemsd, quad, xij, localEdgeNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output line shape data on the edge, with `order + 1` functions.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Output line quadrature points on the first edge of the reference
    !! tetrahedron.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Coordinates of the start and the end of the edge, one column each.
    !! Needs `SIZE(xij, 1) >= obj%nsd` and `SIZE(xij, 2) >= 2`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: localEdgeNumber
    !! One-based local number of the edge in the cell, from 1 to 6.
    !! If present, the interior functions follow the edge orientation.
    !! Then `xij` must hold the two vertices of this edge in the order
    !! of `EdgeConnectivity_Tetrahedron`.
  END SUBROUTINE TetrahedronH1LagFE_GetEdgeElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                             TetrahedronH1LagFE_GetFacePermutation@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Order of the interior nodes of a tetrahedron face
!
! Returns, for each global DOF inside face `localFaceNumber`, the
! number of the local node that sits at its point. Global DOF `k` of
! the face is local interior node `ans(k)` of that face. Both counts
! start at one, at the first interior node of the face.
!
! The local interior nodes of face `f` are the interior nodes of a
! triangle whose corners follow the mesh listing of the face: `[1,3,2]`,
! `[1,2,4]`, `[1,4,3]` or `[2,3,4]`. The global DOFs are the interior
! nodes of the same triangle with its corners sorted by global node
! number. The face orientation `obj%faceOrient(1:2, f)` gives this
! order. Row 1 is the position of the smallest corner in the listing,
! minus one. Row 2 is 1 if the next two corners follow cyclically, and
! -1 if they follow in reverse.
!
! The order is `obj%order`, or `obj%anisoOrder(1)` if the anisotropic
! order is set. A face has `(order - 1) * (order - 2) / 2` interior
! nodes. `ans` is the identity if the order is below 4 or the face
! orientation is not active.
!
! @note
! The routine compares the nodes of the two triangles in barycentric
! lattice coordinates. So the result depends only on the node layout,
! not on the type of interpolation points.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Tetrahedron/TetrahedronH1LagFE_GetFacePermutation_test_1.F90)
!
! See also: [[Tetrahedron_FixOrientOfNptrs]],
! [[TetrahedronH1LagFE_GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TetrahedronH1LagFE_GetFacePermutation( &
    obj, localFaceNumber, ans, tsize)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object of the solution.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the face, from 1 to 4.
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! Local interior node of each global face DOF.
    !! Needs `SIZE(ans) >= tsize`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of interior nodes of the face.
  END SUBROUTINE TetrahedronH1LagFE_GetFacePermutation
END INTERFACE

!----------------------------------------------------------------------------
!                            TetrahedronH1LagFE_GetFacetEdgeOrient@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Global orientation of the edges of a tetrahedron face
!
! Returns, for each edge of face `localFaceNumber`, 1 if the edge runs
! in its global direction and -1 if it runs against it. Edge `ii` of
! the face runs from face vertex `ii` to `ii + 1` (the last one back to
! vertex 1). The face vertices follow the mesh listing of the face,
! see `FacetConnectivity_Tetrahedron`.
!
! The routine combines the direction of the face edge along the cell
! edge with `obj%edgeOrient` of that cell edge. All entries are 1 if the
! edge orientation is not active.
!
! Examples
!
! - [test 4](|classes|FEDOF/examples/GetFacetConnectivity_test_4.F90)
!   uses it through the facet shape data
!
! See also: [[TetrahedronH1LagFE_GetFacePermutation]],
! [[TetrahedronH1LagFE_GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TetrahedronH1LagFE_GetFacetEdgeOrient( &
    obj, localFaceNumber, ans, tsize)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object of the solution.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the face, from 1 to 4.
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! Orientation of each face edge, 1 or -1.
    !! Needs `SIZE(ans) >= 3`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of edges of the face, 3.
  END SUBROUTINE TetrahedronH1LagFE_GetFacetEdgeOrient
END INTERFACE

!----------------------------------------------------------------------------
!     HexahedronH1LagFE_GetLocalElemShapeData@HexahedronH1LagrangeFEMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Evaluate local cell shapes for Hexahedron H1 Lagrange
!
! Fills `elemsd` with the Lagrange shape functions on the reference
! hexahedron. The functions are evaluated at the points of `quad`.
! The routine also copies the quadrature weights into `elemsd`.
!
! It sets these arrays:
!
! 1. `elemsd%N(i, q)`, the value of function `i` at point `q`.
! 2. `elemsd%dNdXi(i, k, q)`, its reference derivative in direction `k`.
!
! The orders in x, y and z are `obj%anisoOrder(1:3)` if the anisotropic
! order is set, else `obj%order` in every direction. Each function is the
! product of three line Lagrange functions, one per direction.
!
! The functions follow the VEFC order of the interpolation points of
! `InterpolationPoint_Hexahedron_`: eight vertex functions, then the
! edge, face and cell functions. The edges are 1-2, 1-4, 1-5, 2-3, 2-6,
! 3-4, 3-7, 4-8, 5-6, 5-8, 6-7 and 7-8. The interior functions of an edge
! run from its first vertex to its second.
!
! If all orders are zero, the cell has one constant function with value
! one. Its derivatives are zero. This case serves a constant DG cell.
!
! The routine does not compute physical coordinates or derivatives.
! Use [[HexahedronH1LagFE_GetGlobalElemShapeData]] for them.
!
! @note
! `obj%GetTotalDOF()` must be `(p + 1)(q + 1)(r + 1)`. Debug builds check
! this.
! @endnote
!
! Formula:
!   $$ N_{iq} = \ell_a(\xi_q)\, \ell_b(\eta_q)\, \ell_c(\zeta_q) $$
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Hexahedron/HexahedronH1LagFE_GetLocalElemShapeData_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Hexahedron/HexahedronH1LagFE_GetLocalElemShapeData_test_2.F90)
!
! See also: [[Hexahedron_GetQuadraturePoints]],
! [[HexahedronH1LagFE_GetGlobalElemShapeData]],
! [[HexahedronH1LagFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE HexahedronH1LagFE_GetLocalElemShapeData(obj, elemsd, &
                                                            quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output shape data of the hexahedron cell.
    !! It holds `obj%GetTotalDOF()` functions at the points of `quad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points on the reference hexahedron.
  END SUBROUTINE HexahedronH1LagFE_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                          HexahedronH1LagFE_GetLocalFacetElemShapeData@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Evaluate local facet shapes for Hexahedron H1 Lagrange
!
! Evaluates the shape functions on one face of a reference hexahedron.
! The routine does two things.
!
! 1. It fills `elemsd` with the cell shape functions at the points of
!    `quad`. These are the cell functions on the face.
! 2. It fills `facetElemsd` with the quadrangle shape functions of the
!    face at the points of `facetQuad`.
!
! Face direction 1 runs from face vertex 1 to 2, direction 2 from face
! vertex 1 to 4. Each has the order of the cell direction it follows, as
! in [[QuadratureOpt_:Hexahedron_GetFacetQuadraturePoints]]. With orders
! `a` and `b`, the face has `(a + 1)(b + 1)` functions in the VEFC order
! of a quadrangle. Local vertex `k` of the face is vertex `k` of the
! reference quadrangle. The routine copies the facet quadrature weights
! into `facetElemsd`.
!
! @note
! The caller must build `quad` and `facetQuad` for the same face, for
! example with [[Hexahedron_GetFacetQuadraturePoints]].
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Hexahedron/HexahedronH1LagFE_GetLocalFacetElemShapeData_test_1.F90)
!
! See also: [[HexahedronH1LagFE_GetLocalElemShapeData]],
! [[Hexahedron_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE HexahedronH1LagFE_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output cell shape data at the points of `quad`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Output shape data of the face at the points of `facetQuad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Cell quadrature points on the selected face.
    TYPE(QuadraturePoint_), INTENT(IN) :: facetQuad
    !! Quadrature points on the face in its own reference coordinates.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the face, from 1 to 6.
  END SUBROUTINE HexahedronH1LagFE_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!    HexahedronH1LagFE_GetGlobalElemShapeData@HexahedronH1LagrangeFEMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Map cell shapes to physical coordinates for Hexahedron H1 Lagrange
!
! Completes the shape data `elemsd` of a hexahedron in physical space.
! It uses the nodal coordinates `xij` and the geometry shape data
! `geoelemsd`. It sets the physical coordinates, the Jacobian and the
! physical derivatives of `elemsd`.
!
! The routine then puts the edge and face functions in the order of the
! global DOFs. It does so only if `elemsd` and `geoelemsd` have different
! numbers of functions, all orders are positive and one is above 2.
!
! 1. If the edge orientation is active, it reverses the interior
!    functions of each edge with orientation `-1`.
! 2. If the face orientation is active, it reorders the interior
!    functions of each face by
!    [[HexahedronH1LagFE_GetFacePermutation]].
!
! Changes:
!   - 2026-12-19: Reorders the face functions from order 3 on.
!
! @note
! Call [[HexahedronH1LagFE_GetLocalElemShapeData]] first, for the
! solution and for the geometry. Both must use the same quadrature
! points.
! @endnote
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Hexahedron/HexahedronH1LagFE_GetGlobalElemShapeData_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Hexahedron/HexahedronH1LagFE_GetGlobalElemShapeData_test_2.F90)
!   face orientation
!
! See also: [[HexahedronH1LagFE_GetLocalElemShapeData]],
! [[HexahedronH1LagFE_GetGlobalFacetElemShapeData]],
! [[HexahedronH1LagFE_GetFacePermutation]]

INTERFACE
  MODULE SUBROUTINE HexahedronH1LagFE_GetGlobalElemShapeData( &
    obj, xij, elemsd, geoelemsd)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoelemsd%nsd` and
    !! `SIZE(xij, 2) >= geoelemsd%nns`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry at the same quadrature points.
  END SUBROUTINE HexahedronH1LagFE_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                         HexahedronH1LagFE_GetGlobalFacetElemShapeData@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Map facet shapes and compute normals for Hexahedron H1 Lagrange
!
! Completes the shape data of one face of a hexahedron in physical
! space. It maps the cell data and the face data, and computes the face
! normal.
!
! 1. It maps `elemsd` as [[HexahedronH1LagFE_GetGlobalElemShapeData]]
!    does, using `geoElemsd`.
! 2. It takes the four vertices of face `localFaceNumber` from `xij`.
!    The faces are `[1,4,3,2]`, `[5,6,7,8]`, `[1,5,8,4]`, `[2,3,7,6]`,
!    `[1,2,6,5]` and `[3,4,8,7]`, so the normal points out of a
!    positively oriented cell.
! 3. It sets the physical coordinates, the Jacobian and the physical
!    derivatives of `facetElemsd` from `geoFacetElemsd`.
! 4. It computes the normal vectors of `facetElemsd`.
! 5. It reorders the functions of `facetElemsd`, as step 1 does for the
!    cell, so that face function `k` belongs to facet DOF `k` of
!    `GetFacetConnectivity`. It reverses the functions of a face edge
!    that runs against its global direction
!    ([[HexahedronH1LagFE_GetFacetEdgeOrient]]), and permutes the interior
!    functions of the face ([[HexahedronH1LagFE_GetFacePermutation]]).
!    Nothing changes below order 3, or if `geoFacetElemsd` has as many
!    functions as `facetElemsd`.
!
! @note
! The geometry face must be bilinear, so `geoFacetElemsd` must hold four
! functions. Debug builds check this.
! @endnote
!
! Changes:
!   - 2026-12-22: Step 5. Before, the face functions kept the local order
!     of the face, so for order 3 and above they did not match the facet
!     DOFs.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Hexahedron/HexahedronH1LagFE_GetGlobalElemShapeData_test_1.F90)
! - [test 4](|classes|FEDOF/examples/GetFacetConnectivity_test_4.F90)
!   face function `k` belongs to facet DOF `k`, up to order 4
!
! See also: [[HexahedronH1LagFE_GetGlobalElemShapeData]],
! [[HexahedronH1LagFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE HexahedronH1LagFE_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution cell at the points of the face.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the solution on the face.
    !! On input it holds the local shapes of the face.
    !! On output it also holds the physical data and the normals.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Local shape data of the geometry cell at the same points as `elemsd`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Local shape data of the geometry face, with four functions.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoFacetElemsd%nsd` and
    !! `SIZE(xij, 2) >= geoElemsd%nns`.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the face, from 1 to 6.
  END SUBROUTINE HexahedronH1LagFE_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!         HexahedronH1LagFE_GetEdgeElemShapeData@HexahedronH1LagrangeFEMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Evaluate line shapes on one edge for Hexahedron H1 Lagrange
!
! Fills `elemsd` with the line Lagrange functions on a straight edge from
! `xij(:, 1)` to `xij(:, 2)`. The functions are in VEFC order: the two
! ends first, then the interior functions from the first end to the
! second. The routine also maps the quadrature points to the edge and
! sets the Jacobian.
!
! The line belongs to one cell direction. It gives the order, the basis
! type and the quadrature rule of the line. If `localEdgeNumber` is
! present, the direction is that of the edge. Otherwise it is `idir`, or
! 1 if `idir` is absent.
!
! If `localEdgeNumber` is present, the interior functions follow the
! edge orientation of the cell: they are reversed if
! `obj%edgeOrient(localEdgeNumber)` is `-1`. Then `xij` must hold the two
! vertices of this edge in the order of `EdgeConnectivity_Hexahedron`.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Hexahedron/HexahedronH1LagFE_GetEdgeElemShapeData_test_1.F90)
!
! See also: [[HexahedronH1LagFE_GetGlobalElemShapeData]],
! [[TetrahedronH1LagFE_GetEdgeElemShapeData]]

INTERFACE
  MODULE SUBROUTINE HexahedronH1LagFE_GetEdgeElemShapeData( &
    obj, elemsd, quad, xij, localEdgeNumber, idir)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output line shape data on the edge, with `order + 1` functions.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Output line quadrature points on the reference line. The line is
    !! the side of the reference hexahedron along x.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Coordinates of the start and the end of the edge, one column each.
    !! Needs `SIZE(xij, 1) >= obj%nsd` and `SIZE(xij, 2) >= 2`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: localEdgeNumber
    !! One-based local number of the edge in the cell, from 1 to 12.
    !! If present, the interior functions follow the edge orientation.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: idir
    !! Cell direction of the line, from 1 to 3. Used only if
    !! `localEdgeNumber` is absent. The default is 1.
  END SUBROUTINE HexahedronH1LagFE_GetEdgeElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!           HexahedronH1LagFE_GetFacePermutation@HexahedronH1LagrangeFEMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Order of the interior nodes of a hexahedron face
!
! Returns, for each global DOF inside face `localFaceNumber`, the local
! interior node of the face that sits at its point. Global DOF `k` of
! the face is local interior node `ans(k)`. Both counts start at one, at
! the first interior node of the face.
!
! The local interior nodes are those of the face quadrangle of
! [[HexahedronH1LagFE_GetLocalFacetElemShapeData]], in VEFC order. Its
! corners follow the mesh listing of the face. The cell lists the
! interior nodes of the face in the same order.
!
! The global DOFs are the interior nodes, in VEFC order, of a quadrangle
! that all cells of the face share. Its first corner is the vertex with
! the smallest global number. Its first direction runs to the neighbour
! with the smaller number, the second to the other neighbour.
! `obj%faceOrient(1:3, localFaceNumber)` relates the two quadrangles:
!
! - entry 3 is 1 if local direction 1 lies along the first global
!   direction, and -1 if it lies along the second,
! - entry 1 is -1 if local direction 1 is reversed,
! - entry 2 is -1 if local direction 2 is reversed.
!
! The routine matches the nodes by their lattice indices. The result
! does not depend on the type of interpolation points, which must lie
! symmetrically in each direction. It is the identity if the face
! orientation is not active or if its three entries are 1.
!
! A face spans two cell directions with orders `a` and `b`. It has
! `(a - 1) * (b - 1)` interior nodes, and none if an order of the cell
! is zero. If entry 3 is -1, the orders along the global directions are
! `b` and `a`.
!
! Changes:
!   - 2026-12-19: Uses the face orientation.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Hexahedron/HexahedronH1LagFE_GetFacePermutation_test_1.F90)
! - [test 2](|classes|BasisOpt/examples/Hexahedron/HexahedronH1LagFE_GetFacePermutation_test_2.F90)
!   all face orientations
!
! See also: [[HexahedronH1LagFE_GetLocalFacetElemShapeData]],
! [[TetrahedronH1LagFE_GetFacePermutation]]

INTERFACE
  MODULE SUBROUTINE HexahedronH1LagFE_GetFacePermutation( &
    obj, localFaceNumber, ans, tsize)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object of the solution.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the face, from 1 to 6.
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! Local interior node of the face for each global face DOF.
    !! Needs `SIZE(ans) >= tsize`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of interior nodes of the face.
  END SUBROUTINE HexahedronH1LagFE_GetFacePermutation
END INTERFACE

!----------------------------------------------------------------------------
!                            HexahedronH1LagFE_GetFacetEdgeOrient@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Global orientation of the edges of a hexahedron face
!
! Returns, for each edge of face `localFaceNumber`, 1 if the edge runs
! in its global direction and -1 if it runs against it. Edge `ii` of
! the face runs from face vertex `ii` to `ii + 1` (the last one back to
! vertex 1). The face vertices follow the mesh listing of the face,
! see `FacetConnectivity_Hexahedron`.
!
! The routine combines the direction of the face edge along the cell
! edge with `obj%edgeOrient` of that cell edge. All entries are 1 if the
! edge orientation is not active.
!
! Examples
!
! - [test 4](|classes|FEDOF/examples/GetFacetConnectivity_test_4.F90)
!   uses it through the facet shape data
!
! See also: [[HexahedronH1LagFE_GetFacePermutation]],
! [[HexahedronH1LagFE_GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE HexahedronH1LagFE_GetFacetEdgeOrient( &
    obj, localFaceNumber, ans, tsize)
    CLASS(BasisOpt_), INTENT(IN) :: obj
    !! Basis options object of the solution.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the face, from 1 to 6.
    INTEGER(I4B), INTENT(INOUT) :: ans(:)
    !! Orientation of each face edge, 1 or -1.
    !! Needs `SIZE(ans) >= 4`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of edges of the face, 4.
  END SUBROUTINE HexahedronH1LagFE_GetFacetEdgeOrient
END INTERFACE

!----------------------------------------------------------------------------
!   HexahedronH1HieFE_GetLocalElemShapeData@HexahedronH1HierarchicalFEMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Evaluate local cell shapes for Hexahedron H1 hierarchical
!
! Fills `elemsd` with the hierarchical shape functions on the reference
! hexahedron. The functions are evaluated at the points of `quad`.
! The routine also copies the quadrature weights into `elemsd`.
!
! It sets these arrays:
!
! 1. `elemsd%N(i, q)`, the value of function `i` at point `q`.
! 2. `elemsd%dNdXi(i, k, q)`, its reference derivative in direction `k`.
!
! The basis uses the orders of the cell, the six faces and the twelve
! edges. For a face with vertices (v1, v2, v3, v4), `obj%faceOrder(1, f)`
! is the order from v1 to v2 and `obj%faceOrder(2, f)` the order from v1
! to v4. Row 3 is not used. Opposite faces may have different orders, as
! in a mesh whose cells have different orders.
!
! The functions come in this order: vertices, edges, faces, cell. The
! edges are 1-2, 1-4, 1-5, 2-3, 2-6, 3-4, 3-7, 4-8, 5-6, 5-8, 6-7 and
! 7-8. The faces are `[1,4,3,2]`, `[5,6,7,8]`, `[1,5,8,4]`, `[2,3,7,6]`,
! `[1,2,6,5]` and `[3,4,8,7]`.
!
! The functions already follow `obj%edgeOrient` and `obj%faceOrient`, so
! two cells give the same functions on a shared edge or face. Their DOFs
! need no reordering.
!
! The routine does not compute physical coordinates or derivatives.
! Use [[HexahedronH1HieFE_GetGlobalElemShapeData]] for them.
!
! Formula:
!   $$ N_{iq} = N_i(\xi_q), \qquad
!   (dNdXi)_{ikq} = \frac{\partial N_i}{\partial \xi_k}(\xi_q) $$
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[Hexahedron_GetQuadraturePoints]],
! [[HexahedronH1HieFE_GetGlobalElemShapeData]],
! [[HexahedronH1HieFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE HexahedronH1HieFE_GetLocalElemShapeData(obj, elemsd, &
                                                            quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output shape data of the hexahedron cell.
    !! It holds `obj%GetTotalDOF()` functions at the points of `quad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points on the reference hexahedron.
  END SUBROUTINE HexahedronH1HieFE_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                           HexahedronH1HieFE_GetLocalFacetElemShapeData@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Evaluate local facet shapes for Hexahedron H1 hierarchical
!
! Evaluates the shape functions on one face of a reference hexahedron.
! The routine does two things.
!
! 1. It fills `elemsd` with the cell shape functions at the points of
!    `quad`. These are the cell functions on the face.
! 2. It fills `facetElemsd` with the hierarchical quadrangle functions of
!    the face at the points of `facetQuad`. It also copies the weights of
!    `facetQuad`.
!
! Face direction 1 runs from face vertex 1 to 2, direction 2 from face
! vertex 1 to 4. The face functions come in this order: the four
! vertices, the edges 1-2, 2-3, 3-4 and 4-1 of the face, the face
! interior. They use the orders and orientations of the cell edges and of
! the face, so each one is the trace of a cell function.
!
! @note
! The caller must build `quad` and `facetQuad` for the same face, for
! example with [[Hexahedron_GetFacetQuadraturePoints]].
! @endnote
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetLocalElemShapeData_test_1.F90)
!   compares the face functions with the cell functions
!
! See also: [[HexahedronH1HieFE_GetLocalElemShapeData]],
! [[HexahedronH1HieFE_GetGlobalFacetElemShapeData]],
! [[Hexahedron_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE HexahedronH1HieFE_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output cell shape data at the points of `quad`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Output shape data of the face at the points of `facetQuad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Cell quadrature points on the selected face.
    TYPE(QuadraturePoint_), INTENT(IN) :: facetQuad
    !! Quadrature points on the face in its own reference coordinates.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the face, from 1 to 6.
  END SUBROUTINE HexahedronH1HieFE_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!  HexahedronH1HieFE_GetGlobalElemShapeData@HexahedronH1HierarchicalFEMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Map cell shapes to physical coordinates for Hexahedron H1
!   hierarchical
!
! Completes the shape data `elemsd` of a hexahedron in physical space.
! It uses the nodal coordinates `xij` and the geometry shape data
! `geoelemsd`. It sets the physical coordinates, the Jacobian and the
! physical derivatives of `elemsd`.
!
! Call [[HexahedronH1HieFE_GetLocalElemShapeData]] first, for the
! solution and for the geometry. Both must use the same quadrature
! points. The local functions already follow the orientation, so the
! routine does not reorder them.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[HexahedronH1HieFE_GetLocalElemShapeData]],
! [[HexahedronH1HieFE_GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE HexahedronH1HieFE_GetGlobalElemShapeData( &
    obj, xij, elemsd, geoelemsd)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoelemsd%nsd` and
    !! `SIZE(xij, 2) >= geoelemsd%nns`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry at the same quadrature points.
  END SUBROUTINE HexahedronH1HieFE_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                          HexahedronH1HieFE_GetGlobalFacetElemShapeData@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Map facet shapes and compute normals for Hexahedron H1
!   hierarchical
!
! Completes the shape data of one face of a hexahedron in physical
! space. It maps the cell data and the face data, and computes the face
! normal.
!
! 1. It maps `elemsd` as [[HexahedronH1HieFE_GetGlobalElemShapeData]]
!    does, using `geoElemsd`.
! 2. It takes the four vertices of face `localFaceNumber` from `xij`. The
!    normal points out of a positively oriented cell.
! 3. It sets the physical coordinates, the Jacobian and the physical
!    derivatives of `facetElemsd` from `geoFacetElemsd`.
! 4. It computes the normal vectors of `facetElemsd`.
!
! Call [[HexahedronH1HieFE_GetLocalFacetElemShapeData]] first, for the
! solution and for the geometry.
!
! @note
! The geometry face must be bilinear, so `geoFacetElemsd` must hold four
! functions. Debug builds check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[HexahedronH1HieFE_GetGlobalElemShapeData]],
! [[HexahedronH1HieFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE HexahedronH1HieFE_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution cell at the points of the face.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the solution on the face.
    !! On input it holds the local shapes of the face.
    !! On output it also holds the physical data and the normals.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Local shape data of the geometry cell at the same points as `elemsd`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Local shape data of the geometry face, with four functions.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoFacetElemsd%nsd` and
    !! `SIZE(xij, 2) >= geoElemsd%nns`.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the face, from 1 to 6.
  END SUBROUTINE HexahedronH1HieFE_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!    HexahedronH1HieFE_GetEdgeElemShapeData@HexahedronH1HierarchicalFEMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Evaluate line shapes on one edge for Hexahedron H1 hierarchical
!
! Fills `elemsd` with the traces of the cell functions on edge
! `localEdgeNumber`: the functions of its two vertices first, then its
! interior functions in increasing degree. The edge runs from `xij(:, 1)`
! to `xij(:, 2)`. These are the two vertices of the edge in the order of
! `EdgeConnectivity_Hexahedron`.
!
! The edge has the order `obj%edgeOrder(localEdgeNumber)`. It uses the
! quadrature rule of the cell direction that it follows. The interior
! functions follow the edge orientation of the cell: if
! `obj%edgeOrient(localEdgeNumber)` is `-1`, the functions of odd degree
! change sign.
!
! The routine also maps the quadrature points to the edge and sets the
! Jacobian.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Hexahedron/HexahedronH1HieFE_GetEdgeElemShapeData_test_1.F90)
!
! See also: [[HexahedronH1HieFE_GetLocalElemShapeData]],
! [[HexahedronH1LagFE_GetEdgeElemShapeData]]

INTERFACE
  MODULE SUBROUTINE HexahedronH1HieFE_GetEdgeElemShapeData( &
    obj, elemsd, quad, xij, localEdgeNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output line shape data on the edge, with
    !! `obj%edgeOrder(localEdgeNumber) + 1` functions.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Output line quadrature points on the biunit line.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Coordinates of the start and the end of the edge, one column each.
    !! Needs `SIZE(xij, 1) >= obj%nsd` and `SIZE(xij, 2) >= 2`.
    INTEGER(I4B), INTENT(IN) :: localEdgeNumber
    !! One-based local number of the edge in the cell, from 1 to 12.
  END SUBROUTINE HexahedronH1HieFE_GetEdgeElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
! TetrahedronH1HieFE_GetLocalElemShapeData@TetrahedronH1HierarchicalFEMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Evaluate local cell shapes for Tetrahedron H1 hierarchical
!
! Fills `elemsd` with the hierarchical shape functions on the reference
! tetrahedron. The functions are evaluated at the points of `quad`.
! The routine also copies the quadrature weights into `elemsd`.
!
! It sets these arrays:
!
! 1. `elemsd%N(i, q)`, the value of function `i` at point `q`.
! 2. `elemsd%dNdXi(i, k, q)`, its reference derivative in direction `k`.
!
! The basis uses the order `obj%cellOrder(1)` of the cell,
! `obj%faceOrder(1, f)` of the four faces and `obj%edgeOrder(e)` of the
! six edges. The other rows of `obj%faceOrder` are not used.
!
! The functions come in this order: vertices, edges, faces, cell. The
! edges are 1-2, 1-3, 1-4, 2-3, 2-4 and 3-4. The faces are `[1,3,2]`,
! `[1,2,4]`, `[1,4,3]` and `[2,3,4]`. Faces have functions from order 3
! on, the cell from order 4 on.
!
! The functions already follow `obj%edgeOrient` and `obj%faceOrient`, so
! two cells give the same functions on a shared edge or face. Their DOFs
! need no reordering.
!
! The routine does not compute physical coordinates or derivatives.
! Use [[TetrahedronH1HieFE_GetGlobalElemShapeData]] for them.
!
! Formula:
!   $$ N_{iq} = N_i(\xi_q), \qquad
!   (dNdXi)_{ikq} = \frac{\partial N_i}{\partial \xi_k}(\xi_q) $$
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[Tetrahedron_GetQuadraturePoints]],
! [[TetrahedronH1HieFE_GetGlobalElemShapeData]],
! [[TetrahedronH1HieFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TetrahedronH1HieFE_GetLocalElemShapeData(obj, elemsd, &
                                                            quad)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output shape data of the tetrahedron cell.
    !! It holds `obj%GetTotalDOF()` functions at the points of `quad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points on the reference tetrahedron.
  END SUBROUTINE TetrahedronH1HieFE_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                           TetrahedronH1HieFE_GetLocalFacetElemShapeData@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Evaluate local facet shapes for Tetrahedron H1 hierarchical
!
! Evaluates the shape functions on one face of a reference tetrahedron.
! The routine does two things.
!
! 1. It fills `elemsd` with the cell shape functions at the points of
!    `quad`. These are the cell functions on the face.
! 2. It fills `facetElemsd` with the functions of the face at the points
!    of `facetQuad`. It also copies the weights of `facetQuad`.
!
! Local vertex `k` of the face is vertex `k` of the reference triangle of
! the same domain. The face functions come in this order: the three
! vertices, the edges 1-2, 2-3 and 3-1 of the face, the face interior.
! They use the orders and orientations of the cell edges and of the face,
! so each one is the trace of a cell function.
!
! @note
! The interior functions are those of `HeirarchicalBasis_Triangle_` in
! another order, and some change their sign. The triangle and the
! tetrahedron of base number them differently.
! @endnote
!
! @note
! The caller must build `quad` and `facetQuad` for the same face, for
! example with [[Tetrahedron_GetFacetQuadraturePoints]].
! @endnote
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetLocalElemShapeData_test_1.F90)
!   compares the face functions with the cell functions
!
! See also: [[TetrahedronH1HieFE_GetLocalElemShapeData]],
! [[TetrahedronH1HieFE_GetGlobalFacetElemShapeData]],
! [[Tetrahedron_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE TetrahedronH1HieFE_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output cell shape data at the points of `quad`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Output shape data of the face at the points of `facetQuad`.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Cell quadrature points on the selected face.
    TYPE(QuadraturePoint_), INTENT(IN) :: facetQuad
    !! Quadrature points on the face in its own reference coordinates.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the face, from 1 to 4.
  END SUBROUTINE TetrahedronH1HieFE_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                               TetrahedronH1HieFE_GetGlobalElemShapeData@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Map cell shapes to physical coordinates for Tetrahedron H1
!   hierarchical
!
! Completes the shape data `elemsd` of a tetrahedron in physical space.
! It uses the nodal coordinates `xij` and the geometry shape data
! `geoelemsd`. It sets the physical coordinates, the Jacobian and the
! physical derivatives of `elemsd`.
!
! Call [[TetrahedronH1HieFE_GetLocalElemShapeData]] first, for the
! solution and for the geometry. Both must use the same quadrature
! points. The local functions already follow the orientation, so the
! routine does not reorder them.
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[TetrahedronH1HieFE_GetLocalElemShapeData]],
! [[TetrahedronH1HieFE_GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TetrahedronH1HieFE_GetGlobalElemShapeData( &
    obj, xij, elemsd, geoelemsd)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoelemsd%nsd` and
    !! `SIZE(xij, 2) >= geoelemsd%nns`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry at the same quadrature points.
  END SUBROUTINE TetrahedronH1HieFE_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                          TetrahedronH1HieFE_GetGlobalFacetElemShapeData@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Map facet shapes and compute normals for Tetrahedron H1
!   hierarchical
!
! Completes the shape data of one face of a tetrahedron in physical
! space. It maps the cell data and the face data, and computes the face
! normal.
!
! 1. It maps `elemsd` as [[TetrahedronH1HieFE_GetGlobalElemShapeData]]
!    does, using `geoElemsd`.
! 2. It takes the three vertices of face `localFaceNumber` from `xij`. The
!    normal points out of a positively oriented cell.
! 3. It sets the physical coordinates, the Jacobian and the physical
!    derivatives of `facetElemsd` from `geoFacetElemsd`.
! 4. It computes the normal vectors of `facetElemsd`.
!
! Call [[TetrahedronH1HieFE_GetLocalFacetElemShapeData]] first, for the
! solution and for the geometry.
!
! @note
! The geometry face must be linear, so `geoFacetElemsd` must hold three
! functions. Debug builds check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|TetrahedronH1HierarchicalFE/examples/TetrahedronH1HierarchicalFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[TetrahedronH1HieFE_GetGlobalElemShapeData]],
! [[TetrahedronH1HieFE_GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TetrahedronH1HieFE_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data of the solution cell at the points of the face.
    !! On input it holds the local shapes of the cell.
    !! On output it also holds the physical data.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Shape data of the solution on the face.
    !! On input it holds the local shapes of the face.
    !! On output it also holds the physical data and the normals.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Local shape data of the geometry cell at the same points as `elemsd`.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Local shape data of the geometry face, with three functions.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the cell, one column per geometry node.
    !! Needs `SIZE(xij, 1) >= geoFacetElemsd%nsd` and
    !! `SIZE(xij, 2) >= geoElemsd%nns`.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! One-based local number of the face, from 1 to 4.
  END SUBROUTINE TetrahedronH1HieFE_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                 TetrahedronH1HieFE_GetEdgeElemShapeData@...
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Evaluate line shapes on one edge for Tetrahedron H1 hierarchical
!
! Fills `elemsd` with the traces of the cell functions on edge
! `localEdgeNumber`: the functions of its two vertices first, then its
! interior functions in increasing degree. The edge runs from `xij(:, 1)`
! to `xij(:, 2)`. These are the two vertices of the edge in the order of
! `EdgeConnectivity_Tetrahedron`.
!
! The edge has the order `obj%edgeOrder(localEdgeNumber)`. The quadrature
! points lie on the first edge of the reference tetrahedron and use the
! quadrature options of the cell. The interior functions follow the edge
! orientation of the cell: if `obj%edgeOrient(localEdgeNumber)` is `-1`,
! the functions of odd degree change sign.
!
! The routine also maps the quadrature points to the edge and sets the
! Jacobian.
!
! Examples
!
! - [test 1](|classes|BasisOpt/examples/Tetrahedron/TetrahedronH1HieFE_GetEdgeElemShapeData_test_1.F90)
!
! See also: [[TetrahedronH1HieFE_GetLocalElemShapeData]],
! [[TetrahedronH1LagFE_GetEdgeElemShapeData]]

INTERFACE
  MODULE SUBROUTINE TetrahedronH1HieFE_GetEdgeElemShapeData( &
    obj, elemsd, quad, xij, localEdgeNumber)
    CLASS(BasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object of the solution.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Output line shape data on the edge, with
    !! `obj%edgeOrder(localEdgeNumber) + 1` functions.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Output line quadrature points on the first edge of the reference
    !! tetrahedron.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Coordinates of the start and the end of the edge, one column each.
    !! Needs `SIZE(xij, 1) >= obj%nsd` and `SIZE(xij, 2) >= 2`.
    INTEGER(I4B), INTENT(IN) :: localEdgeNumber
    !! One-based local number of the edge in the cell, from 1 to 6.
  END SUBROUTINE TetrahedronH1HieFE_GetEdgeElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE BasisOpt_Class
