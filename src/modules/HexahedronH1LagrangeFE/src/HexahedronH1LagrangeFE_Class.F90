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
! summary: HexahedronH1LagrangeFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE HexahedronH1LagrangeFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE HexahedronH1FE_Class, ONLY: HexahedronH1FE_

IMPLICIT NONE

PRIVATE

PUBLIC :: HexahedronH1LagrangeFE_
PUBLIC :: HexahedronH1LagrangeFEPointer_
PUBLIC :: HexahedronH1LagrangeFEPointer

PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                    HexahedronH1LagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: HexahedronH1LagrangeFE finite element interfaces
!
! Lagrange finite element on a hexahedron (H1 conforming).
! It extends [[HexahedronH1FE_]] and adds no data components.
! It inherits the state and basis options of the parent type.
!
! The type overrides the shape data methods and `SetOrder`. The orders
! in x, y and z can differ.
!
! Changes:
!   - 2026-12-18: Implement the shape data methods and `SetOrder`
!
! Use `HexahedronH1LagrangeFEPointer` to allocate an object.
! The caller owns the allocation.
! To free it, call its `DEALLOCATE` binding, then the intrinsic
! `DEALLOCATE`.
!
! Examples
!
! - [test 1](|classes|HexahedronH1LagrangeFE/examples/HexahedronH1LagrangeFE_EmptyConstructor_test_1.F90)
!
! See also: [[HexahedronH1FE_]], [[AbstractFE_]]
TYPE, EXTENDS(HexahedronH1FE_) :: HexahedronH1LagrangeFE_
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
  !! Set the hexahedron Lagrange polynomial orders.
END TYPE HexahedronH1LagrangeFE_

!----------------------------------------------------------------------------
!                                             HexahedronH1LagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable HexahedronH1LagrangeFE pointer wrapper
!
! Wraps a pointer to [[HexahedronH1LagrangeFE_]], so that you can build
! arrays of pointers.
! The wrapper does not own its target.
! Keep an owning reference to free the target later.
!
! See also: [[HexahedronH1LagrangeFE_]]
TYPE :: HexahedronH1LagrangeFEPointer_
  CLASS(HexahedronH1LagrangeFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element; null by default.
END TYPE HexahedronH1LagrangeFEPointer_

!----------------------------------------------------------------------------
!                                      HexahedronH1LagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an uninitialized finite element target
!
! Allocates a new, uninitialized `HexahedronH1LagrangeFE_` object.
! It does not initiate the object.
!
! The caller owns the allocation.
! To free it, call the `DEALLOCATE` binding of the object, then the
! intrinsic `DEALLOCATE` on the pointer.
!
! Returns:
!   ans : TYPE(HexahedronH1LagrangeFE_) - pointer to the new object
!
! Examples
!
! - [test 1](|classes|HexahedronH1LagrangeFE/examples/HexahedronH1LagrangeFE_EmptyConstructor_test_1.F90)
!
! See also: [[HexahedronH1LagrangeFE_]]

INTERFACE HexahedronH1LagrangeFEPointer
  MODULE FUNCTION obj_HexahedronH1LagrangeFEPointer1() RESULT(ans)
    TYPE(HexahedronH1LagrangeFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_HexahedronH1LagrangeFEPointer1
END INTERFACE HexahedronH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                                          LagrangeFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Allocates and initiates a `HexahedronH1LagrangeFE_`
!
! Allocates a new scalar finite element and initiates it.
!
! The element has the topology `Hexahedron`, the continuity `"H1"` and
! the basis family `"Lagrange"`, with the order `order` in every
! direction. The routine reads `quadratureOrder` as the accuracy order of
! the quadrature rule, the same in every direction.
!
! @note
! The caller owns the pointer. Call `ans%DEALLOCATE()` to reset the
! element. Then free it with the intrinsic `DEALLOCATE`.
! @endnote
!
! Changes:
!   - 2026-12-18: Implemented
!
! Returns:
!   ans : `TYPE(HexahedronH1LagrangeFE_), POINTER` - the new element
!
! Examples
!
! - [test 1](|classes|HexahedronH1LagrangeFE/examples/HexahedronH1LagrangeFE_Constructor_test_1.F90)
!
! See also: [[HexahedronH1LagrangeFE_]]

INTERFACE HexahedronH1LagrangeFEPointer
  MODULE FUNCTION obj_HexahedronH1LagrangeFEPointer2( &
    order, nsd, ipType, basisType, alpha, beta, lambda, cellOrient, &
    quadratureType, quadratureOrder, quadratureAlpha, quadratureBeta, &
    quadratureLambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order of the element in every direction.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! Physical spatial dimension of the finite element.
    INTEGER(I4B), INTENT(IN) :: ipType
    !! Interpolation point type code; use TypeInterpolationOpt constants.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType(:)
    !! Polynomial basis type code(s); use TypePolynomialOpt constants.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi alpha parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi beta parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical parameters by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(3)
    !! Cell orientation data; conventions depend on element topology.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature rule type codes by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder(:)
    !! Quadrature accuracy order; the first entry serves all directions.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha(:)
    !! Quadrature Jacobi alpha parameters by direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta(:)
    !! Quadrature Jacobi beta parameters by direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda(:)
    !! Quadrature ultraspherical parameters by direction.
    TYPE(HexahedronH1LagrangeFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_HexahedronH1LagrangeFEPointer2
END INTERFACE HexahedronH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Deallocates a vector of `HexahedronH1LagrangeFE_` objects
!
! Resets each element of `obj` and then deallocates the vector.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! Examples
!
! - [test 1](|classes|HexahedronH1LagrangeFE/examples/HexahedronH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Ptr_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(HexahedronH1LagrangeFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Allocatable finite element value vector to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Deallocates a vector of `HexahedronH1LagrangeFEPointer_`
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
! - [test 1](|classes|HexahedronH1LagrangeFE/examples/HexahedronH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(HexahedronH1LagrangeFEPointer_), ALLOCATABLE, &
      INTENT(INOUT) :: obj(:)
    !! Allocatable pointer-wrapper vector; target allocations are not freed.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                               GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Computes shape data on the reference hexahedron
!
! Computes the shape functions at the quadrature points `quad`. The
! result holds the basis values, their reference derivatives and the
! quadrature weights. See
! [[BasisOpt_:HexahedronH1LagFE_GetLocalElemShapeData]] for the order of
! the functions.
!
! The caller prepares `quad`, for example with `GetQuadraturePoints`.
! The routine works on the reference hexahedron. Use
! `GetGlobalElemShapeData` to map the result to a physical element.
!
! Changes:
!   - 2026-12-18: Implemented
!
! Examples
!
! - [test 1](|classes|HexahedronH1LagrangeFE/examples/HexahedronH1LagrangeFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[HexahedronH1LagrangeFE_:GetLocalFacetElemShapeData]],
! [[HexahedronH1LagrangeFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(HexahedronH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data at the points of `quad`; the output.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the reference hexahedron.
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetLocalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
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
! - [test 1](|classes|HexahedronH1LagrangeFE/examples/HexahedronH1LagrangeFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[HexahedronH1LagrangeFE_:GetLocalElemShapeData]],
! [[HexahedronH1LagrangeFE_:GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(HexahedronH1LagrangeFE_), INTENT(INOUT) :: obj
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
! summary: Set the hexahedron Lagrange polynomial orders
!
! Sets the polynomial orders of the element in x, y and z and updates
! its number of degrees of freedom (DOF), `(p + 1)(q + 1)(r + 1)`.
!
! The routine takes the orders from the first argument present in this
! list.
!
! 1. `order`, the same in every direction.
! 2. `anisoOrder`, one entry per direction.
! 3. `cellOrder`, one entry per direction.
!
! If `anisoOrder` or `cellOrder` has fewer than three entries, the last
! entry serves the remaining directions. Equal orders give an isotropic
! element, different orders an anisotropic one. The other arguments are
! not used. In a debug build, the routine raises an error if none of the
! three is present.
!
! @note
! This routine does not change the quadrature rule.
! @endnote
!
! Changes:
!   - 2026-12-18: Implemented
!
! Examples
!
! - [test 1](|classes|HexahedronH1LagrangeFE/examples/HexahedronH1LagrangeFE_SetOrder_test_1.F90)
!
! See also: [[HexahedronH1LagrangeFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(HexahedronH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Polynomial order in every direction; used first if present.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Orders in x, y and z; used if `order` is absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Orders in x, y and z; used if the others are absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Not used.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Not used.
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetGlobalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Maps cell shape data to the physical hexahedron
!
! Maps the reference shape data in `elemsd` to the physical element.
! It sets the physical coordinates, the Jacobian and the physical
! derivatives. The geometry comes from the node coordinates `xij` and
! the geometry shape data `geoelemsd`. It also reverses the interior
! functions of the edges with orientation `-1`; see
! [[BasisOpt_:HexahedronH1LagFE_GetGlobalElemShapeData]].
!
! Before the call, fill `elemsd` and `geoelemsd` with
! `GetLocalElemShapeData` at the same quadrature points.
!
! Changes:
!   - 2026-12-18: Implemented
!
! Examples
!
! - [test 1](|classes|HexahedronH1LagrangeFE/examples/HexahedronH1LagrangeFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[HexahedronH1LagrangeFE_:GetLocalElemShapeData]],
! [[HexahedronH1LagrangeFE_:GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(HexahedronH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Reference cell shape data on input; physical data on output.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical node coordinates. Each row is a coordinate direction and
    !! each column is a geometry node.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Cell shape data of the geometry element, at the same points.
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetGlobalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Map face shapes and compute normals
!
! Maps the reference face shape data to the physical element. It
! updates `elemsd` and `facetElemsd` for the local face
! `localFaceNumber`, and computes the outward normal of the face.
!
! Before the call, prepare the data as follows.
!
! 1. Fill `elemsd` and `facetElemsd` with
!    [[HexahedronH1LagrangeFE_:GetLocalFacetElemShapeData]].
! 2. Fill `geoElemsd` and `geoFacetElemsd` with the same routine on the
!    geometry element, using the same quadrature points.
!
! The face geometry is bilinear. It uses the four vertices of the face.
!
! Examples
!
! - [test 1](|classes|HexahedronH1LagrangeFE/examples/HexahedronH1LagrangeFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[HexahedronH1LagrangeFE_:GetLocalFacetElemShapeData]],
! [[HexahedronH1LagrangeFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(HexahedronH1LagrangeFE_), INTENT(INOUT) :: obj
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
!
!----------------------------------------------------------------------------

END MODULE HexahedronH1LagrangeFE_Class
