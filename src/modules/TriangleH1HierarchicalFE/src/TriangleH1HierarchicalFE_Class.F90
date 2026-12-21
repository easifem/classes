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
! summary: TriangleH1HierarchicalFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE TriangleH1HierarchicalFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE TriangleH1FE_Class, ONLY: TriangleH1FE_
IMPLICIT NONE
PRIVATE

PUBLIC :: TriangleH1HierarchicalFE_
PUBLIC :: TriangleH1HierarchicalFEPointer_
PUBLIC :: TriangleH1HierarchicalFEPointer

PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                  TriangleH1HierarchicalFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Hierarchical H1 finite element on a triangle
!
! Describes a continuous H1 element on a triangle. It uses hierarchical
! polynomials.
!
! The type extends [[TriangleH1FE_]] and adds no components. It inherits
! the initiation state and the basis options from that type. It
! overrides the shape data methods and `SetOrder`.
!
! Reset an object with its `DEALLOCATE` binding. If you made it with
! `TriangleH1HierarchicalFEPointer`, free it afterwards with the intrinsic
! `DEALLOCATE`.
!
! Examples
!
! - [test 1](|classes|TriangleH1HierarchicalFE/examples/TriangleH1HierarchicalFE_Constructor_test_1.F90)
! - [test 2](|classes|TriangleH1HierarchicalFE/examples/TriangleH1HierarchicalFE_Shapes_test_1.F90)
!   shape data on the cell and on a facet
!
TYPE, EXTENDS(TriangleH1FE_) :: TriangleH1HierarchicalFE_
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
  !! Update triangle hierarchical degrees and DOF count.
END TYPE TriangleH1HierarchicalFE_

!----------------------------------------------------------------------------
!                                            TriangleH1HierarchicalFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `TriangleH1HierarchicalFE_`
!
! Holds one pointer to a `TriangleH1HierarchicalFE_` object. Use it to
! build arrays of element pointers.
!
! The wrapper does not own its target. Keep another reference to the
! target, so that you can deallocate it later.
!
! The component `ptr` is null at start.
!
TYPE :: TriangleH1HierarchicalFEPointer_
  CLASS(TriangleH1HierarchicalFE_), POINTER :: ptr => NULL()
  !! Pointer to the element; null at start
END TYPE TriangleH1HierarchicalFEPointer_

!----------------------------------------------------------------------------
!                                     TriangleH1HierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocates an uninitiated `TriangleH1HierarchicalFE_` object
!
! Allocates a new `TriangleH1HierarchicalFE_` object and returns a pointer
! to it. The object is not initiated.
!
! The caller owns the object. When finished, call its `DEALLOCATE`
! binding to reset it. Then free it with the intrinsic `DEALLOCATE`.
!
! Returns:
!   ans : `TYPE(TriangleH1HierarchicalFE_), POINTER` - new object
!
! Examples
!
! - [test 1](|classes|TriangleH1HierarchicalFE/examples/TriangleH1HierarchicalFE_EmptyConstructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TriangleH1HierarchicalFEPointer
  MODULE FUNCTION obj_TriangleH1HierarchicalFEPointer1() RESULT(ans)
    TYPE(TriangleH1HierarchicalFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_TriangleH1HierarchicalFEPointer1
END INTERFACE TriangleH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                     TriangleH1HierarchicalFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Allocates and initiates a `TriangleH1HierarchicalFE_` object
!
! Allocates a new scalar finite element and initiates it.
!
! The element has the topology `Triangle`, the continuity `"H1"` and the
! basis family `"Hierarchical"`. The routine reads `quadratureOrder` as
! the accuracy order of the quadrature rule. It reads the first entry of
! each quadrature array.
!
! If `cellOrder`, `faceOrder`, `cellOrient` or `faceOrient` has one entry,
! that entry serves the whole cell or all facets.
!
! The caller owns the object. When finished, call its `DEALLOCATE`
! binding to reset it. Then free it with the intrinsic `DEALLOCATE`.
!
! Returns:
!   ans : `TYPE(TriangleH1HierarchicalFE_), POINTER` - new object
!
! Examples
!
! - [test 1](|classes|TriangleH1HierarchicalFE/examples/TriangleH1HierarchicalFE_Constructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TriangleH1HierarchicalFEPointer
  MODULE FUNCTION obj_TriangleH1HierarchicalFEPointer2( &
    cellOrder, faceOrder, nsd, cellOrient, faceOrient, quadratureType, &
    quadratureOrder, quadratureAlpha, quadratureBeta, quadratureLambda) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: cellOrder(:)
    !! Cell polynomial degrees.
    INTEGER(I4B), INTENT(IN) :: faceOrder(:, :)
    !! Facet polynomial degrees, three rows and one column per facet.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! Number of spatial dimensions.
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
    TYPE(TriangleH1HierarchicalFE_), POINTER :: ans
    !! Allocated and initiated finite element target.
  END FUNCTION obj_TriangleH1HierarchicalFEPointer2
END INTERFACE TriangleH1HierarchicalFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `TriangleH1HierarchicalFE_` objects
!
! Resets each element of `obj` and then deallocates the vector.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! Examples
!
! - [test 1](|classes|TriangleH1HierarchicalFE/examples/TriangleH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Ptr_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(TriangleH1HierarchicalFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Allocatable finite element value vector to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `TriangleH1HierarchicalFEPointer_`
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
! - [test 1](|classes|TriangleH1HierarchicalFE/examples/TriangleH1HierarchicalFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(TriangleH1HierarchicalFEPointer_), ALLOCATABLE, &
      INTENT(INOUT) :: obj(:)
    !! Allocatable pointer-wrapper vector; target allocations are not freed.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                           GetLocalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Computes shape data on the reference triangle
!
! Computes the hierarchical shape functions at the quadrature points
! `quad`. The result holds the basis values, their reference derivatives
! and the quadrature weights.
!
! The caller prepares `quad`, for example with `GetQuadraturePoints`.
! The routine works on the reference triangle. Use
! `GetGlobalElemShapeData` to map the result to a physical element.
!
! Examples
!
! - [test 1](|classes|TriangleH1HierarchicalFE/examples/TriangleH1HierarchicalFE_Shapes_test_1.F90)
!
! See also: [[TriangleH1HierarchicalFE_:GetLocalFacetElemShapeData]],
! [[TriangleH1HierarchicalFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(TriangleH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data at the points of `quad`; the output.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points on the reference triangle.
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                       GetLocalFacetElemShapeData@GetMethods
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
! - [test 1](|classes|TriangleH1HierarchicalFE/examples/TriangleH1HierarchicalFE_Shapes_test_1.F90)
!
! See also: [[TriangleH1HierarchicalFE_:GetLocalElemShapeData]],
! [[TriangleH1HierarchicalFE_:GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(TriangleH1HierarchicalFE_), INTENT(INOUT) :: obj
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
!                                          GetGlobalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Maps cell shape data to a physical element
!
! Converts the shape data `elemsd` from the reference triangle to the
! physical triangle with vertex coordinates `xij`. The routine updates
! `elemsd` in place. It fills the physical coordinates of the points, the
! Jacobian and the derivatives with respect to the physical coordinates.
!
! Before the call, fill `elemsd` with `GetLocalElemShapeData`. Fill
! `geoelemsd` with `GetLocalElemShapeData` of a linear geometry element
! at the same quadrature points.
!
! Examples
!
! - [test 1](|classes|TriangleH1HierarchicalFE/examples/TriangleH1HierarchicalFE_Shapes_test_1.F90)
!
! See also: [[TriangleH1HierarchicalFE_:GetLocalElemShapeData]],
! [[TriangleH1HierarchicalFE_:GetGlobalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(TriangleH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data on the reference triangle. On output, it holds
    !! the data on the physical triangle.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the physical triangle. Each column is one
    !! vertex and each row is one coordinate direction.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Shape data of the geometry element at the same quadrature points.
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetGlobalFacetElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-16
! summary: Maps facet shape data to a physical element and gets normals
!
! Converts the shape data on one facet from the reference triangle to the
! physical triangle with vertex coordinates `xij`. A facet of a triangle
! is an edge. The routine updates `elemsd` and `facetElemsd` in place.
! It also computes the normal vectors at the facet points.
!
! Before the call, fill the four shape data arguments with
! `GetLocalFacetElemShapeData` for the same facet and quadrature points.
! Use a linear geometry element for `geoElemsd` and `geoFacetElemsd`.
!
! The routine keeps the order of the facet functions, also on a reversed
! facet. The local functions already contain the orientation.
!
! Changes:
!   - 2026-12-17: It keeps the order of the functions on a reversed facet.
!
! Examples
!
! - [test 1](|classes|TriangleH1HierarchicalFE/examples/GetGlobalFacetElemShapeData_test_1.F90)
!   with a cubic element and a reversed facet
! - [test 2](|classes|TriangleH1HierarchicalFE/examples/TriangleH1HierarchicalFE_Shapes_test_1.F90)
!
! See also: [[TriangleH1HierarchicalFE_:GetLocalFacetElemShapeData]],
! [[TriangleH1HierarchicalFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(TriangleH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data at the facet points. On output, it holds the data
    !! on the physical triangle.
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! Facet shape data at the facet points. On output, it holds the data
    !! on the physical facet, with the normal vectors.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! Shape data of the geometry element at the facet points.
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! Facet shape data of the geometry element, with two end points.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the physical triangle. Each column is one
    !! vertex and each row is one coordinate direction.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local facet number, starting from 1.
  END SUBROUTINE obj_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Sets the hierarchical orders and the DOF count of the element
!
! Sets the polynomial orders of the element and updates the total number
! of degrees of freedom (DOF).
!
! You can call it in two ways.
!
! 1. Pass `order`. The routine uses this one order for the cell and for
!    all three facets. It then computes the DOF count from it.
! 2. Pass both `cellOrder` and `faceOrder`. The facets can then have
!    different orders. The DOF count comes from the first cell order and
!    from the orders of the first three facets.
!
! @note
! If `order` is present, the routine uses the first way. It then ignores
! `cellOrder` and `faceOrder` unless you pass both of them.
! @endnote
!
! In a DEBUG build, the routine reports an error when `order` is absent
! and `cellOrder` and `faceOrder` are not both present.
!
! The arguments `anisoOrder`, `edgeOrder` and `tEdge` are not used.
!
! Changes:
!
! - 2026-11-08: `cellOrder` and `faceOrder` take precedence over `order`.
! - 2026-12-17: `order` sets three facet orders instead of four.
!
! Examples
!
! - [test 1](|classes|TriangleH1HierarchicalFE/examples/TriangleH1HierarchicalFE_SetOrder_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(TriangleH1HierarchicalFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! One polynomial order for the cell and all facets.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell orders. Used together with `faceOrder`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Facet orders. Used together with `cellOrder`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Not used.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Number of active entries in `cellOrder`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Number of active columns in `faceOrder`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Not used.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Passed on to the checks that store `cellOrder` and `faceOrder`.
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TriangleH1HierarchicalFE_Class
