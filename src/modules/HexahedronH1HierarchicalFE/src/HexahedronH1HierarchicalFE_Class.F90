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
!

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: HexahedronH1HierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE HexahedronH1HierarchicalFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE HexahedronH1FE_Class, ONLY: HexahedronH1FE_
USE UserFunction_Class, ONLY: UserFunction_

IMPLICIT NONE

PRIVATE

PUBLIC :: HexahedronH1HierarchicalFE_
PUBLIC :: HexahedronH1HierarchicalFEPointer_
PUBLIC :: HexahedronH1HierarchicalFEPointer

PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                HexahedronH1HierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: HexahedronH1HierarchicalFE finite element interfaces
!
! Hierarchical finite element on a hexahedron (H1 conforming).
! It extends [[HexahedronH1FE_]] and adds no data components.
! It inherits the state and basis options of the parent type.
!
! The cell, the six faces and the twelve edges have their own orders. The
! functions come in this order: vertices, edges, faces, cell. Each one is
! a product of Lobatto functions on the biunit hexahedron.
!
! The type overrides the binding `SetOrder`, the four bindings of the
! cell and facet shape data, and `GetFacetDOFValue` and
! `GetEdgeDOFValue`, which give boundary values. The shape functions
! follow the orientation of the edges and faces, so `FixOrientOfNptrs`
! changes nothing.
!
! Changes:
!   - 2026-12-19: Implements `SetOrder`, `GetLocalElemShapeData` and
!     `GetGlobalElemShapeData`. Adds `GetLocalFacetElemShapeData` and
!     `GetGlobalFacetElemShapeData`.
!   - 2026-12-19: Implements `GetFacetDOFValue` and `GetEdgeDOFValue`.
!
! Use `HexahedronH1HierarchicalFEPointer` to allocate an object.
! The caller owns the allocation.
! To free it, call its `DEALLOCATE` binding, then the intrinsic
! `DEALLOCATE`.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_EmptyConstructor_test_1.F90)
! - [test 2](|classes|FEDOF/examples/H1HexHierarchical_test_1.F90)
!   two cells with different orders
!
! See also: [[HexahedronH1FE_]], [[AbstractFE_]]
TYPE, EXTENDS(HexahedronH1FE_) :: HexahedronH1HierarchicalFE_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Evaluate reference cell shape data.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetLocalFacetElemShapeData => obj_GetLocalFacetElemShapeData
  !! Evaluate reference cell traces and face shapes.
  PROCEDURE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Map cell shape data to physical coordinates.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetGlobalFacetElemShapeData => obj_GetGlobalFacetElemShapeData
  !! Map face shapes and compute normals.
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set the orders of the cell, the faces and the edges.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetFacetDOFValueFromSTFunc => obj_GetFacetDOFValueFromSTFunc
  !! Project a user function on a face.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetFacetDOFValueFromConstant => obj_GetFacetDOFValueFromConstant
  !! Project the unit constant on a face.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetEdgeDOFValueFromSTFunc => obj_GetEdgeDOFValueFromSTFunc
  !! Project a user function on an edge.
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetEdgeDOFValueFromConstant => obj_GetEdgeDOFValueFromConstant
  !! Project the unit constant on an edge.
END TYPE HexahedronH1HierarchicalFE_

!----------------------------------------------------------------------------
!                                         HexahedronH1HierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable HexahedronH1HierarchicalFE pointer wrapper
!
! Wraps a pointer to [[HexahedronH1HierarchicalFE_]], so that you can
! build arrays of pointers.
! The wrapper does not own its target.
! Keep an owning reference to free the target later.
!
! See also: [[HexahedronH1HierarchicalFE_]]
TYPE :: HexahedronH1HierarchicalFEPointer_
  CLASS(HexahedronH1HierarchicalFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element; null by default.
END TYPE HexahedronH1HierarchicalFEPointer_

!----------------------------------------------------------------------------
!                                  HexahedronH1HierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an uninitialized finite element target
!
! Allocates a new, uninitialized `HexahedronH1HierarchicalFE_` object.
! It does not initiate the object.
!
! The caller owns the allocation.
! To free it, call the `DEALLOCATE` binding of the object, then the
! intrinsic `DEALLOCATE` on the pointer.
!
! Returns:
!   ans : TYPE(HexahedronH1HierarchicalFE_) - pointer to the new object
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_EmptyConstructor_test_1.F90)
!
! See also: [[HexahedronH1HierarchicalFE_]]

INTERFACE HexahedronH1HierarchicalFEPointer
  MODULE FUNCTION obj_HexahedronH1HierarchicalFEPointer1() RESULT(ans)
    TYPE(HexahedronH1HierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_HexahedronH1HierarchicalFEPointer1
END INTERFACE HexahedronH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                      HierarchicalFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Allocate and initialize a finite element target
!
! Allocates a new scalar finite element and initializes it. The cell, the
! faces and the edges all get the order `order`. To give them separate
! orders, call [[HexahedronH1HierarchicalFE_:SetOrder]] afterwards.
!
! The routine reads `quadratureOrder` as accuracy orders of the
! quadrature rule. The quadrature settings are the same in all
! directions.
!
! The caller owns the result. Call its `DEALLOCATE` binding, then the
! intrinsic `DEALLOCATE`, when done.
!
! Returns:
!   ans : TYPE(HexahedronH1HierarchicalFE_) - pointer to the new element
!
! Changes:
!   - 2026-12-19: Initializes the element; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_Constructor_test_1.F90)
!
! See also: [[HexahedronH1HierarchicalFE_]]

INTERFACE HexahedronH1HierarchicalFEPointer
  MODULE FUNCTION obj_HexahedronH1HierarchicalFEPointer2( &
    order, nsd, cellOrient, quadratureType, quadratureOrder, &
    quadratureAlpha, quadratureBeta, quadratureLambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Order of the cell, the faces and the edges.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! Physical spatial dimension of the finite element.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(3)
    !! Cell orientation data; conventions depend on element topology.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature rule type codes by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder(:)
    !! Quadrature accuracy orders by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha(:)
    !! Quadrature Jacobi alpha parameters by direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta(:)
    !! Quadrature Jacobi beta parameters by direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda(:)
    !! Quadrature ultraspherical parameters by direction.
    TYPE(HexahedronH1HierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_HexahedronH1HierarchicalFEPointer2
END INTERFACE HexahedronH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Deallocates a vector of `HexahedronH1HierarchicalFE_` objects
!
! Resets each element of `obj` and then deallocates the vector.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Ptr_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(HexahedronH1HierarchicalFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Allocatable finite element value vector to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Deallocates a vector of `HexahedronH1HierarchicalFEPointer_`
!
! Resets the target of each associated pointer, nullifies the pointer and
! then deallocates the vector `obj`.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! @note
! The routine does not free the targets.
! Use the intrinsic `DEALLOCATE` on them if you own them.
! @endnote
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(HexahedronH1HierarchicalFEPointer_), ALLOCATABLE, &
      INTENT(INOUT) :: obj(:)
    !! Allocatable pointer-wrapper vector; target allocations are not freed.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                               GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Gets the shape data on the reference hexahedron
!
! Fills `elemsd` with the shape functions, their reference derivatives
! and the weights at the points `quad` of the reference element. The
! caller must prepare `quad` first.
!
! The functions follow the orientation of the edges and faces. See
! [[BasisOpt_:HexahedronH1HieFE_GetLocalElemShapeData]].
!
! Changes:
!   - 2026-12-19: Implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[AbstractFE_:GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data, or cell traces at a facet quadrature rule.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Cell quadrature, or reference cell points restricted to a facet.
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetLocalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Computes shape data on one face of the reference hexahedron
!
! Computes shape data on the local face `localFaceNumber` of the
! reference hexahedron. A face of a hexahedron is a quadrangle.
!
! 1. `elemsd` receives the cell shape functions at the face points
!    given by `quad`.
! 2. `facetElemsd` receives the quadrangle shape functions of the face
!    at the points given by `facetQuad`.
!
! The caller must prepare both quadrature rules. They must
! describe the same points. Call `GetFacetQuadraturePoints` to get them.
!
! The routine works on the reference hexahedron. Use
! `GetGlobalFacetElemShapeData` to map the result to a physical element.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[HexahedronH1HierarchicalFE_:GetLocalElemShapeData]],
! [[HexahedronH1HierarchicalFE_:GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data at the face points of `quad`; the output.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Face shape data at the points of `facetQuad`; the output.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Face points in reference hexahedron coordinates.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! The same points in face reference coordinates.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, from 1 to 6.
  END SUBROUTINE obj_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Sets the orders of the cell, the faces and the edges
!
! Sets the orders of the element and updates its number of degrees of
! freedom (DOF). It needs `order`, `anisoOrder` or `cellOrder`. Debug
! builds check this.
!
! 1. The cell takes `cellOrder`, else `anisoOrder`, else `order`.
! 2. The faces take `faceOrder`. Without it, each face direction takes the
!    order of the cell direction it follows, from `anisoOrder`, else
!    `order`, else `cellOrder`.
! 3. The edges take `edgeOrder`. Without it, each edge takes the order of
!    its cell direction, from the same source as the faces.
!
! If `anisoOrder` or `cellOrder` has fewer than three entries, the last
! entry serves the remaining directions.
!
! For a face with vertices (v1, v2, v3, v4), row 1 of `faceOrder` is the
! order from v1 to v2 and row 2 the order from v1 to v4. Row 3 is not
! used. The faces are `[1,4,3,2]`, `[5,6,7,8]`, `[1,5,8,4]`,
! `[2,3,7,6]`, `[1,2,6,5]` and `[3,4,8,7]`. The edges are 1-2, 1-4, 1-5,
! 2-3, 2-6, 3-4, 3-7, 4-8, 5-6, 5-8, 6-7 and 7-8.
!
! Formula:
!   $$ tdof = 8 + \sum_{e=1}^{12} (p_e-1)
!      + \sum_{f=1}^{6} (p_{f1}-1)(p_{f2}-1) $$
!   $$ + (p_{c1}-1)(p_{c2}-1)(p_{c3}-1) $$
!
! Changes:
!   - 2026-12-19: Implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_SetOrder_test_1.F90)
!
! See also: [[AbstractFE_:SetOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! One order for all directions.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Anisotropic approximation orders by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell orders in x, y and z.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Face orders, three rows and one column per face.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Approximation orders on the edges.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Number of entries of `cellOrder` to read. Default is its size.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of columns of `faceOrder` to read. Default is 6.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Number of entries of `edgeOrder` to read. Default is 12.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! If true, debug builds check the sizes of `faceOrder` and
    !! `edgeOrder`.
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetGlobalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Gets the shape data on a physical hexahedron
!
! Maps the shape data `elemsd` from the reference element to the
! physical element with nodal coordinates `xij`. It sets the physical
! coordinates, the Jacobian and the physical derivatives.
!
! Before the call, fill `elemsd` and `geoelemsd` with
! `GetLocalElemShapeData` at the same quadrature points.
!
! Changes:
!   - 2026-12-19: Implemented; it was a placeholder.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[AbstractFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data, or cell traces at a facet quadrature rule.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical geometry-node coordinates; coordinate directions are rows.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Required prepared geometry shapes at matching reference points.
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetGlobalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Map face shapes and compute normals
!
! Maps the reference face shape data to the physical element. It
! updates `elemsd` and `facetElemsd` for the local face
! `localFaceNumber`, and computes the outward normal of the face.
!
! Before the call, prepare the data as follows.
!
! 1. Fill `elemsd` and `facetElemsd` with
!    [[HexahedronH1HierarchicalFE_:GetLocalFacetElemShapeData]].
! 2. Fill `geoElemsd` and `geoFacetElemsd` with the same routine on the
!    geometry element, using the same quadrature points.
!
! The face geometry is bilinear. It uses the four vertices of the face.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[HexahedronH1HierarchicalFE_:GetLocalFacetElemShapeData]],
! [[HexahedronH1HierarchicalFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Reference cell shape data on the face points; physical data on
    !! output.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Reference face shape data on input; physical data on output.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Cell shape data of the geometry element, at the same points.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Face shape data of the geometry element, at the same points.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical node coordinates. Each row is a coordinate direction and
    !! each column is a geometry node.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, from 1 to 6.
  END SUBROUTINE obj_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Project a user function on a face of a hexahedron
!
! Projects a user function of space and time on face `localFaceNumber`
! at one time. Set the orientation of the element first. The face shape
! data must come from `GetGlobalFacetElemShapeData` for the same face.
!
! If `onlyFaceBubble` is false, the routine projects the function on all
! functions of the face: its vertices, its edges 1-2, 2-3, 3-4 and 4-1,
! and its interior.
!
! If `onlyFaceBubble` is true, it returns only the DOFs inside the face.
! It does these steps.
!
! 1. It takes the function values at the four vertices of the face.
! 2. It takes the DOFs inside each edge of the face from
!    [[obj_GetEdgeDOFValueFromSTFunc]].
! 3. It projects the function minus its vertex and edge parts on the
!    interior functions of the face.
!
! Each face function is the trace of a cell function, so the values are
! in the order of the global DOFs of the face.
!
! For a vector function, `icompo` selects the component.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetFacetDOFValue_test_1.F90)
!
! See also: [[obj_GetEdgeDOFValueFromSTFunc]],
! [[obj_GetFacetDOFValueFromConstant]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromSTFunc( &
    obj, elemsd, facetElemsd, xij, times, localFaceNumber, func, ans, tsize, &
    massMat, ipiv, funcValue, onlyFaceBubble, icompo)
    CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell on the face. Not used.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Global shape data of the face.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the cell. Each column is one vertex.
    REAL(DFP), INTENT(IN) :: times
    !! Time at which `func` is evaluated.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local number of the face, from 1 to 6.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar or vector function of `(x, y, z, t)`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Coefficients. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix. It must fit the face basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for values at the quadrature points of the face and
    !! of its edges.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only the DOFs inside the face.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Component of a vector function. The default is 1.
  END SUBROUTINE obj_GetFacetDOFValueFromSTFunc
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetFacetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Project the unit constant on a face of a hexahedron
!
! Projects the constant function one on face `localFaceNumber`. Multiply
! the result by a constant to get the DOFs of that constant. The steps
! are those of [[obj_GetFacetDOFValueFromSTFunc]]. The vertex functions
! add up to one, so the DOFs inside the face are zero.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetFacetDOFValue_test_1.F90)
!
! See also: [[obj_GetFacetDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetDOFValueFromConstant( &
    obj, elemsd, facetElemsd, xij, localFaceNumber, ans, tsize, &
    massMat, ipiv, funcValue, onlyFaceBubble, icompo)
    CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the cell on the face. Not used.
    TYPE(ElemShapeData_), INTENT(INOUT) :: facetElemsd
    !! Global shape data of the face.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the cell. Each column is one vertex.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local number of the face, from 1 to 6.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Coefficients. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of coefficients returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix. It must fit the face basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for values at the quadrature points of the face and
    !! of its edges.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only the DOFs inside the face.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Not used.
  END SUBROUTINE obj_GetFacetDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetEdgeDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Project a user function on an edge of a hexahedron
!
! Projects a user function of space and time on edge `localEdgeNumber`
! at one time. It returns the DOFs inside the edge, in the order of the
! global DOFs of the edge. Set the orientation of the element first.
!
! The routine takes the function values at the two vertices of the edge.
! It then projects the function minus its vertex part on the interior
! functions of the edge. Each edge has its own order.
!
! For a vector function, `icompo` selects the component.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetEdgeDOFValue_test_1.F90)
!
! See also: [[obj_GetFacetDOFValueFromSTFunc]],
! [[obj_GetEdgeDOFValueFromConstant]]

INTERFACE
  MODULE SUBROUTINE obj_GetEdgeDOFValueFromSTFunc( &
    obj, xij, times, localEdgeNumber, func, ans, tsize, massMat, ipiv, &
    funcValue, icompo)
    CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the cell. Each column is one vertex.
    REAL(DFP), INTENT(IN) :: times
    !! Time at which `func` is evaluated.
    INTEGER(I4B), INTENT(IN) :: localEdgeNumber
    !! Local number of the edge, from 1 to 12.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar or vector function of `(x, y, z, t)`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values inside the edge. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix. It must fit the edge basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for values at the quadrature points of the edge.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Component of a vector function. The default is 1.
  END SUBROUTINE obj_GetEdgeDOFValueFromSTFunc
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetEdgeDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Project the unit constant on an edge of a hexahedron
!
! Projects the constant function one on edge `localEdgeNumber`. Multiply
! the result by a constant to get the DOFs of that constant. The steps
! are those of [[obj_GetEdgeDOFValueFromSTFunc]]. The vertex functions
! add up to one, so the DOFs inside the edge are zero.
!
! Examples
!
! - [test 1](|classes|HexahedronH1HierarchicalFE/examples/HexahedronH1HierarchicalFE_GetEdgeDOFValue_test_1.F90)
!
! See also: [[obj_GetEdgeDOFValueFromSTFunc]]

INTERFACE
  MODULE SUBROUTINE obj_GetEdgeDOFValueFromConstant( &
    obj, xij, localEdgeNumber, ans, tsize, massMat, ipiv, funcValue)
    CLASS(HexahedronH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the cell. Each column is one vertex.
    INTEGER(I4B), INTENT(IN) :: localEdgeNumber
    !! Local number of the edge, from 1 to 12.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values inside the edge. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values returned in `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix. It must fit the edge basis.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the LU pivots.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for values at the quadrature points of the edge.
  END SUBROUTINE obj_GetEdgeDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE HexahedronH1HierarchicalFE_Class
