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
! summary: QuadrangleH1LagrangeFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE QuadrangleH1LagrangeFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE QuadrangleH1FE_Class, ONLY: QuadrangleH1FE_
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
PRIVATE

PUBLIC :: QuadrangleH1LagrangeFE_
PUBLIC :: QuadrangleH1LagrangeFEPointer_
PUBLIC :: QuadrangleH1LagrangeFEPointer

PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                     QuadrangleH1LagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Finite element type for H1 Lagrange basis on a quadrangle
!
! `QuadrangleH1LagrangeFE_` is a finite element with an H1 continuous
! Lagrange basis on a quadrangle.
! It extends `QuadrangleH1FE_` and adds no data components.
! It inherits the state and the basis options (`opt`) of its parent.
!
! The type overrides the shape-data routines and `SetOrder` with
! versions for the quadrangle Lagrange basis.
!
! @note
! `QuadrangleH1LagrangeFEPointer` returns an allocated target. Without
! arguments, the target is not initialized. The caller owns it. Call the
! `DEALLOCATE` binding of the target first, then the intrinsic
! `DEALLOCATE`.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_EmptyConstructor_test_1.F90)
!   empty constructor
! - [test 2](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Constructor_test_1.F90)
!   constructor
!
! See also: [[QuadrangleH1FE_]]
TYPE, EXTENDS(QuadrangleH1FE_) :: QuadrangleH1LagrangeFE_
CONTAINS
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Get shape data on the reference quadrangle
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetLocalFacetElemShapeData => obj_GetLocalFacetElemShapeData
  !! Get shape data on the reference quadrangle and on one of its facets
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Map shape data from the reference to the physical quadrangle
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetGlobalFacetElemShapeData => obj_GetGlobalFacetElemShapeData
  !! Map facet shape data to physical space and compute facet normals
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set the polynomial order of the element
END TYPE QuadrangleH1LagrangeFE_

!----------------------------------------------------------------------------
!                                              QuadrangleH1LagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `QuadrangleH1LagrangeFE_`
!
! Holds one pointer, `ptr`, to a `QuadrangleH1LagrangeFE_` target.
! The pointer is disassociated by default.
! Use the wrapper to build arrays of pointers.
!
! @note
! The wrapper does not own its target. Deallocate the target through
! `ptr` before the wrapper goes out of scope.
! @endnote
!
! See also: [[QuadrangleH1LagrangeFE_]]
TYPE :: QuadrangleH1LagrangeFEPointer_
  CLASS(QuadrangleH1LagrangeFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element; disassociated by default
END TYPE QuadrangleH1LagrangeFEPointer_

!----------------------------------------------------------------------------
!                                       QuadrangleH1LagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an uninitialized `QuadrangleH1LagrangeFE_` target
!
! Allocates a new `QuadrangleH1LagrangeFE_` and returns a pointer to it.
! It does not initiate the element. Call `Initiate` on the result
! before use.
!
! The caller owns the target. When done, call the `DEALLOCATE` binding
! of the target and then the intrinsic `DEALLOCATE`.
!
! Returns:
!   ans : `TYPE(QuadrangleH1LagrangeFE_), POINTER` - the new target
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_EmptyConstructor_test_1.F90)
! - [test 2](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[QuadrangleH1LagrangeFE_]]

INTERFACE QuadrangleH1LagrangeFEPointer
  MODULE FUNCTION obj_QuadrangleH1LagrangeFEPointer1() RESULT(ans)
    TYPE(QuadrangleH1LagrangeFE_), POINTER :: ans
    !! pointer to the new, uninitialized finite element
  END FUNCTION obj_QuadrangleH1LagrangeFEPointer1
END INTERFACE QuadrangleH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                       QuadrangleH1LagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Allocate and initialize a finite element target
!
! Allocates a new scalar finite element and initializes it.
!
! The element has the topology `Quadrangle`, the continuity `"H1"` and the
! basis family `"Lagrange"`. The order is the same in both directions.
! The routine reads `quadratureOrder` as accuracy orders of the quadrature
! rule.
!
! If `quadratureIsHomogeneous` is true, the first entry of each quadrature
! array serves both directions. If it is false or absent, pass one entry
! per direction.
!
! The caller owns the target. Call its `DEALLOCATE` binding, then the
! intrinsic `DEALLOCATE`, when done.
!
! Returns:
!   ans : `TYPE(QuadrangleH1LagrangeFE_), POINTER` - the new element
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Constructor_test_1.F90)
!
! See also: [[QuadrangleH1LagrangeFE_]]

INTERFACE QuadrangleH1LagrangeFEPointer
  MODULE FUNCTION obj_QuadrangleH1LagrangeFEPointer2( &
    order, nsd, ipType, basisType, alpha, beta, lambda, cellOrient, &
    faceOrient, quadratureIsHomogeneous, quadratureType, quadratureOrder, &
    quadratureAlpha, quadratureBeta, quadratureLambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial degree of the element
    INTEGER(I4B), INTENT(IN) :: nsd
    !! number of spatial dimensions
    INTEGER(I4B), INTENT(IN) :: ipType
    !! interpolation point type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType(:)
    !! polynomial basis types; one entry serves both directions
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi parameter `alpha` of the basis
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi parameter `beta` of the basis
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! ultraspherical parameter `lambda` of the basis
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! cell orientation flags
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! facet orientation flags, three rows and one column per facet
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsHomogeneous
    !! if true, the quadrature settings are the same in all directions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! quadrature rule types
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder(:)
    !! quadrature accuracy orders
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha(:)
    !! Jacobi parameter `alpha` of the quadrature rule
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta(:)
    !! Jacobi parameter `beta` of the quadrature rule
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda(:)
    !! ultraspherical parameter `lambda` of the quadrature rule
    TYPE(QuadrangleH1LagrangeFE_), POINTER :: ans
    !! pointer to the new, initialized element
  END FUNCTION obj_QuadrangleH1LagrangeFEPointer2
END INTERFACE QuadrangleH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `QuadrangleH1LagrangeFE_` objects
!
! Resets each element of `obj` and then deallocates the vector.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Ptr_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(QuadrangleH1LagrangeFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Allocatable finite element value vector to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `QuadrangleH1LagrangeFEPointer_`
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
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(QuadrangleH1LagrangeFEPointer_), ALLOCATABLE, &
      INTENT(INOUT) :: obj(:)
    !! Allocatable pointer-wrapper vector; target allocations are not freed.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                              GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Get shape data on the reference quadrangle
!
! Evaluates the Lagrange basis and its reference derivatives at the
! points of `quad`. It stores the result in `elemsd`, with the
! quadrature weights.
!
! The routine does not map to physical space. Use
! `GetGlobalElemShapeData` for that.
!
! For order zero, the basis is one constant function equal to one.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[QuadrangleH1LagrangeFE_:GetGlobalElemShapeData]],
! [[QuadrangleH1LagrangeFE_:GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(QuadrangleH1LagrangeFE_), INTENT(INOUT) :: obj
    !! finite element object
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! shape data on the reference quadrangle
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! quadrature points on the reference quadrangle
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetLocalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Get shape data on the reference quadrangle and one facet
!
! Evaluates the cell basis at the points of `quad`. It stores the
! values of the cell basis on the facet in `elemsd`.
! It also evaluates the facet basis at the points of `facetQuad`
! and stores it in `facetElemsd`.
!
! `quad` and `facetQuad` must describe the same points on the facet
! `localFaceNumber`. The first is in cell coordinates, the second in
! facet coordinates.
!
! The routine does not map to physical space. Use
! `GetGlobalFacetElemShapeData` for that.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[QuadrangleH1LagrangeFE_:GetGlobalFacetElemShapeData]],
! [[QuadrangleH1LagrangeFE_:GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(QuadrangleH1LagrangeFE_), INTENT(INOUT) :: obj
    !! finite element object
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! cell shape data at the points of `quad`
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! facet shape data at the points of `facetQuad`
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! facet quadrature points in cell reference coordinates
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! the same points in facet reference coordinates
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number, starting from 1
  END SUBROUTINE obj_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetGlobalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Map shape data from the reference to the physical quadrangle
!
! Maps the shape data in `elemsd` to the physical quadrangle given by
! the nodal coordinates `xij`.
! It sets the physical coordinates, the Jacobian and the physical
! derivatives of the basis in `elemsd`.
!
! Call `GetLocalElemShapeData` first for both `elemsd` and `geoelemsd`,
! with the same quadrature points.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[QuadrangleH1LagrangeFE_:GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(QuadrangleH1LagrangeFE_), INTENT(INOUT) :: obj
    !! finite element object
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! shape data from `GetLocalElemShapeData`; mapped on output
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the geometry, one column per node
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! geometry shape data at the same quadrature points as `elemsd`
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetGlobalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-16
! summary: Map facet shape data to physical space and compute normals
!
! Maps the cell shape data in `elemsd` and the facet shape data in
! `facetElemsd` to the physical quadrangle given by `xij`.
! It also computes the normal vectors on the facet `localFaceNumber`.
!
! Call `GetLocalFacetElemShapeData` first for both the element and
! its geometry.
!
! @note
! The facet geometry is the straight line between the two end nodes of
! the facet. Facets with curved geometry are not supported.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[QuadrangleH1LagrangeFE_:GetLocalFacetElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalFacetElemShapeData( &
    obj, elemsd, facetElemsd, localFaceNumber, geoElemsd, geoFacetElemsd, xij)
    CLASS(QuadrangleH1LagrangeFE_), INTENT(INOUT) :: obj
    !! finite element object
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! cell shape data from `GetLocalFacetElemShapeData`; mapped on output
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! facet shape data from `GetLocalFacetElemShapeData`; mapped on output
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoElemsd
    !! geometry cell shape data at the same points as `elemsd`
    TYPE(ElemShapedata_), INTENT(INOUT) :: geoFacetElemsd
    !! geometry facet shape data at the same points as `facetElemsd`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the geometry, one column per node
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number, starting from 1
  END SUBROUTINE obj_GetGlobalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetOrder@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Set the polynomial order of the element
!
! Sets the polynomial orders of the element in x and y. It then updates
! the number of degrees of freedom to match.
!
! The orders come from the first argument present in this list:
!
! 1. `order` sets the same order in both directions.
! 2. `anisoOrder` holds the orders in x and y.
! 3. `cellOrder` holds the orders in x and y.
!
! An array of size one sets the same order in both directions.
!
! @note
! Give at least one of `order`, `anisoOrder` and `cellOrder`.
! The orders of the sides follow from the orders of the cell. The
! routine ignores `faceOrder` and `edgeOrder`.
! @endnote
!
! Changes:
!   - 2026-12-17: `anisoOrder(2)` and `cellOrder` are used.
!
! Examples
!
! - [test 1](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_SetOrder_test_1.F90)
! - [test 2](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_SetOrder_test_2.F90)
!   with different orders in x and y
! - [test 3](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_Orientation_test_1.F90)
! - [test 4](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_FacetFunction_test_1.F90)
! - [test 5](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_SpaceTimeFacet_test_1.F90)
! - [test 6](|classes|QuadrangleH1LagrangeFE/examples/QuadrangleH1LagrangeFE_SpaceTimeFacet_test_2.F90)
!
! See also: [[QuadrangleH1FE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(QuadrangleH1LagrangeFE_), INTENT(INOUT) :: obj
    !! finite element object
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! isotropic polynomial order
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! orders in x and y; used when `order` is absent
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! orders in x and y; used when `order` and `anisoOrder` are absent
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! not used
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! not used
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE QuadrangleH1LagrangeFE_Class
