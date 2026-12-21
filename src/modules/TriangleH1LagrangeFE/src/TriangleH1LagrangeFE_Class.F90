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
! summary: TriangleH1LagrangeFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE TriangleH1LagrangeFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE TriangleH1FE_Class, ONLY: TriangleH1FE_
IMPLICIT NONE
PRIVATE

PUBLIC :: TriangleH1LagrangeFE_
PUBLIC :: TriangleH1LagrangeFEPointer_
PUBLIC :: TriangleH1LagrangeFEPointer

PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
! TriangleH1LagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Lagrange H1 finite element on a triangle
!
! Describes a continuous H1 element on a triangle. It uses Lagrange
! polynomials.
!
! The type extends [[TriangleH1FE_]] and adds no components. It inherits
! the initiation state and the basis options from that type. It
! overrides the shape data methods and `SetOrder`.
!
! Reset an object with its `DEALLOCATE` binding. If you made it with
! `TriangleH1LagrangeFEPointer`, free it afterwards with the intrinsic
! `DEALLOCATE`.
!
TYPE, EXTENDS(TriangleH1FE_) :: TriangleH1LagrangeFE_
CONTAINS
  ! Deferred methods from TriangleH1FE_
  !@Methods

  ! Deferred methods from AbstractFE_
  !@Methods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Evaluate reference cell shape data.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetLocalFacetElemShapeData => obj_GetLocalFacetElemShapeData
  !! Evaluate reference cell traces and facet shapes.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Map cell shape data to physical coordinates.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetGlobalFacetElemShapeData => obj_GetGlobalFacetElemShapeData
  !! Map facet shapes and compute normals.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set the triangle Lagrange polynomial degree.
END TYPE TriangleH1LagrangeFE_

!----------------------------------------------------------------------------
!                                               TriangleH1LagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `TriangleH1LagrangeFE_`
!
! Holds one pointer to a `TriangleH1LagrangeFE_` object. Use it to
! build arrays of element pointers.
!
! The wrapper does not own its target. Keep another reference to the
! target, so that you can deallocate it later.
!
! The component `ptr` is null at start.
!
TYPE :: TriangleH1LagrangeFEPointer_
  CLASS(TriangleH1LagrangeFE_), POINTER :: ptr => NULL()
  !! Pointer to the element; null at start
END TYPE TriangleH1LagrangeFEPointer_

!----------------------------------------------------------------------------
!                                        TriangleH1LagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocates an uninitiated `TriangleH1LagrangeFE_` object
!
! Allocates a new `TriangleH1LagrangeFE_` object and returns a pointer
! to it. The object is not initiated.
!
! The caller owns the object. When finished, call its `DEALLOCATE`
! binding to reset it. Then free it with the intrinsic `DEALLOCATE`.
!
! Returns:
!   ans : `TYPE(TriangleH1LagrangeFE_), POINTER` - new object
!
! Examples
!
! - [test 1](|classes|TriangleH1LagrangeFE/examples/TriangleH1LagrangeFE_EmptyConstructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TriangleH1LagrangeFEPointer
  MODULE FUNCTION obj_TriangleH1LagrangeFEPointer1() RESULT(ans)
    TYPE(TriangleH1LagrangeFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_TriangleH1LagrangeFEPointer1
END INTERFACE TriangleH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                        TriangleH1LagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Allocates and initiates a `TriangleH1LagrangeFE_` object
!
! Allocates a new scalar finite element and initiates it.
!
! The element has the topology `Triangle`, the continuity `"H1"` and the
! basis family `"Lagrange"`. The routine reads `quadratureOrder` as the
! accuracy order of the quadrature rule. It reads the first entry of each
! quadrature array.
!
! The caller owns the object. When finished, call its `DEALLOCATE`
! binding to reset it. Then free it with the intrinsic `DEALLOCATE`.
!
! Returns:
!   ans : `TYPE(TriangleH1LagrangeFE_), POINTER` - new object
!
! Examples
!
! - [test 1](|classes|TriangleH1LagrangeFE/examples/TriangleH1LagrangeFE_Constructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TriangleH1LagrangeFEPointer
  MODULE FUNCTION obj_TriangleH1LagrangeFEPointer2( &
    order, nsd, ipType, basisType, alpha, beta, lambda, cellOrient, &
    faceOrient, quadratureType, quadratureOrder, quadratureAlpha, &
    quadratureBeta, quadratureLambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial degree of the element.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! Number of spatial dimensions.
    INTEGER(I4B), INTENT(IN) :: ipType
    !! Interpolation point type.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType(:)
    !! Polynomial basis types.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi parameter `alpha` of the basis.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi parameter `beta` of the basis.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical parameter `lambda` of the basis.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! Cell orientation flags.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! Facet orientation flags, three rows and one column per facet.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature rule type.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder(:)
    !! Quadrature accuracy order.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha(:)
    !! Jacobi parameter `alpha` of the quadrature rule.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta(:)
    !! Jacobi parameter `beta` of the quadrature rule.
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda(:)
    !! Ultraspherical parameter `lambda` of the quadrature rule.
    TYPE(TriangleH1LagrangeFE_), POINTER :: ans
    !! Allocated and initiated finite element target.
  END FUNCTION obj_TriangleH1LagrangeFEPointer2
END INTERFACE TriangleH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `TriangleH1LagrangeFE_` objects
!
! Resets each element of `obj` and then deallocates the vector.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! Examples
!
! - [test 1](|classes|TriangleH1LagrangeFE/examples/TriangleH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Ptr_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(TriangleH1LagrangeFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Allocatable finite element value vector to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `TriangleH1LagrangeFEPointer_`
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
! - [test 1](|classes|TriangleH1LagrangeFE/examples/TriangleH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(TriangleH1LagrangeFEPointer_), ALLOCATABLE, &
      INTENT(INOUT) :: obj(:)
    !! Allocatable pointer-wrapper vector; target allocations are not freed.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                              GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Computes shape data on the reference triangle
!
! Computes the shape functions at the quadrature points `quad`. The
! result holds the basis values, their reference derivatives and the
! quadrature weights.
!
! The caller prepares `quad`, for example with `GetQuadraturePoints`.
! The routine works on the reference triangle. Use
! `GetGlobalElemShapeData` to map the result to a physical element.
!
! Examples
!
! - [test 1](|classes|TriangleH1LagrangeFE/examples/TriangleH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[TriangleH1LagrangeFE_:GetLocalFacetElemShapeData]],
! [[TriangleH1LagrangeFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(TriangleH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data at the points of `quad`; the output.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the reference triangle.
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetLocalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Computes shape data on one facet of the reference triangle
!
! Computes shape data on the local facet `localFaceNumber` of the
! reference triangle. A facet of a triangle is an edge.
!
! 1. `elemsd` receives the cell shape functions at the facet points
!    given by `quad`.
! 2. `facetElemsd` receives the facet shape functions at the points
!    given by `facetQuad`.
!
! The caller must prepare both quadrature rules. They must
! describe the same points. Call `GetFacetQuadraturePoints` to get them.
!
! The routine works on the reference triangle. Use
! `GetGlobalFacetElemShapeData` to map the result to a physical element.
!
! Examples
!
! - [test 1](|classes|TriangleH1LagrangeFE/examples/TriangleH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[TriangleH1LagrangeFE_:GetLocalElemShapeData]],
! [[TriangleH1LagrangeFE_:GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(TriangleH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data at the facet points of `quad`; the output.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Facet shape data at the points of `facetQuad`; the output.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Facet points in reference triangle coordinates.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! The same points in facet reference coordinates.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local facet number, starting from 1.
  END SUBROUTINE obj_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetGlobalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Map cell shape data to physical coordinates
!
! Maps the reference shape data in `elemsd` to the physical element. The
! physical element has the node coordinates `xij`.
!
! Before the call, prepare the data as follows.
!
! 1. Fill `elemsd` with
!    [[TriangleH1LagrangeFE_:GetLocalElemShapeData]].
! 2. Fill `geoelemsd` with the same routine on the geometry element,
!    using the same quadrature points.
!
! The routine updates `elemsd` with the physical coordinates, the
! Jacobian and the physical derivatives of the shape functions.
!
! Examples
!
! - [test 1](|classes|TriangleH1LagrangeFE/examples/TriangleH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[TriangleH1LagrangeFE_:GetLocalElemShapeData]],
! [[TriangleH1LagrangeFE_:GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(TriangleH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Reference cell shape data on input; physical data on output.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical node coordinates. Each row is a coordinate direction and
    !! each column is a geometry node.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Reference shape data of the geometry element, at the same points.
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetGlobalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-16
! summary: Map facet shapes and compute normals
!
! Maps the reference facet shape data to the physical element. It
! updates `elemsd` and `facetElemsd` for the local facet
! `localFaceNumber`.
!
! Before the call, prepare the data as follows.
!
! 1. Fill `elemsd` and `facetElemsd` with
!    [[TriangleH1LagrangeFE_:GetLocalFacetElemShapeData]].
! 2. Fill `geoElemsd` and `geoFacetElemsd` with the same routine on the
!    geometry element, using the same quadrature points.
!
! The facet geometry is linear. It uses the two end points of the facet.
!
! Examples
!
! - [test 1](|classes|TriangleH1LagrangeFE/examples/TriangleH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[TriangleH1LagrangeFE_:GetLocalFacetElemShapeData]],
! [[TriangleH1LagrangeFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(TriangleH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Reference cell shape data on the facet points; physical data on
    !! output.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Reference facet shape data on input; physical data on output.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Cell shape data of the geometry element, at the same points.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Facet shape data of the geometry element, at the same points.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical node coordinates. Each row is a coordinate direction and
    !! each column is a geometry node.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local facet number, starting from 1.
  END SUBROUTINE obj_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetOrder@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Set the triangle Lagrange polynomial degree
!
! Sets the polynomial degree of the element and updates its number of
! degrees of freedom (DOF).
!
! The element uses one isotropic degree. The routine picks it from the
! first argument present in this list.
!
! 1. `order`
! 2. `anisoOrder(1)`
! 3. `cellOrder(1)`
!
! The other arguments are not used. In a debug build, the routine raises an
! error if none of the three is present.
!
! @note
! This routine does not change the quadrature rule.
! @endnote
!
! Examples
!
! - [test 1](|classes|TriangleH1LagrangeFE/examples/TriangleH1LagrangeFE_SetOrder_test_1.F90)
!
! See also: [[TriangleH1LagrangeFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(TriangleH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Polynomial degree; used first if present.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Anisotropic orders; only `anisoOrder(1)` is used, if `order` is absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell orders; only `cellOrder(1)` is used, if the others are absent.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Not used by this class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Not used by this class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Not used by this class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Not used by this class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Not used by this class.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Not used by this class.
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TriangleH1LagrangeFE_Class
