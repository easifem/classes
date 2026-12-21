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
! summary: LineH1LagrangeFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE LineH1LagrangeFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE LineH1FE_Class, ONLY: LineH1FE_
IMPLICIT NONE
PRIVATE

PUBLIC :: LineH1LagrangeFE_
PUBLIC :: LineH1LagrangeFEPointer_
PUBLIC :: LineH1LagrangeFEPointer

PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          LineH1LagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: H1 finite element on a line, Lagrange basis
!
! Finite element on a line with the Lagrange basis.
! It extends [[LineH1FE_]] and adds no data components.
! It implements the shape data and order bindings of [[AbstractFE_]].
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Constructor_test_1.F90)
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Shapes_test_1.F90)
!   shape data
!
! See also: [[LineH1FE_]], [[LineH1LagrangeFEPointer]]

TYPE, EXTENDS(LineH1FE_) :: LineH1LagrangeFE_
CONTAINS
  ! Deferred methods from LineH1FE_
  ! None

  ! Deferred methods from AbstractFE_
  !@Methods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Evaluate reference cell shape data.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetLocalFacetElemShapeData => obj_GetLocalFacetElemShapeData
  !! Evaluate reference shape data at one end point.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Map cell shape data to physical coordinates.
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set the line Lagrange polynomial degree.
END TYPE LineH1LagrangeFE_

!----------------------------------------------------------------------------
!                                                    LineH1LagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `LineH1LagrangeFE_`
!
! Holds one pointer to a `LineH1LagrangeFE_` object. Use it to build
! arrays of pointers, because Fortran has no array of pointers.
!
! The pointer `ptr` is null by default. The wrapper does not own its
! target. Keep another reference to the target if you must deallocate it.
!
TYPE :: LineH1LagrangeFEPointer_
  CLASS(LineH1LagrangeFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element; null by default.
END TYPE LineH1LagrangeFEPointer_

!----------------------------------------------------------------------------
!                                             LineH1LagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an uninitialized finite element target
!
! Returns a pointer to a new `LineH1LagrangeFE_` object.
! The object is not initialized.
!
! The caller owns the pointer. When finished, follow these steps.
!
! 1. Call the `DEALLOCATE` binding of the object.
! 2. Release the pointer with the intrinsic `DEALLOCATE`.
!
! Returns:
! ans : TYPE(LineH1LagrangeFE_), POINTER - the new, uninitialized object
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_EmptyConstructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE LineH1LagrangeFEPointer
  MODULE FUNCTION obj_LineH1LagrangeFEPointer1() RESULT(ans)
    TYPE(LineH1LagrangeFE_), POINTER :: ans
    !! new, uninitialized finite element object
  END FUNCTION obj_LineH1LagrangeFEPointer1
END INTERFACE LineH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                             LineH1LagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Allocate and initialize a finite element target
!
! Allocates a new scalar finite element and initializes it.
!
! The element has the topology `Line`, the continuity `"H1"` and the basis
! family `"Lagrange"`. The routine reads `quadratureOrder` as the accuracy
! order of the quadrature rule. It reads the first entry of each
! quadrature array.
!
! The caller owns the pointer. Call its `DEALLOCATE` binding, then the
! intrinsic `DEALLOCATE`, when done.
!
! Returns:
!   ans : `TYPE(LineH1LagrangeFE_), POINTER` - the new element
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Constructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE LineH1LagrangeFEPointer
  MODULE FUNCTION obj_LineH1LagrangeFEPointer2( &
    order, nsd, ipType, basisType, alpha, beta, lambda, cellOrient, &
    quadratureType, quadratureOrder, quadratureAlpha, quadratureBeta, &
    quadratureLambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial degree of the element
    INTEGER(I4B), INTENT(IN) :: nsd
    !! number of spatial dimensions
    INTEGER(I4B), INTENT(IN) :: ipType
    !! interpolation point type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType(:)
    !! polynomial basis type
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi parameter `alpha` of the basis
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi parameter `beta` of the basis
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! ultraspherical parameter `lambda` of the basis
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! cell orientation flag; the routine reads the first entry
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! quadrature rule type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder(:)
    !! quadrature accuracy order
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha(:)
    !! Jacobi parameter `alpha` of the quadrature rule
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta(:)
    !! Jacobi parameter `beta` of the quadrature rule
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda(:)
    !! ultraspherical parameter `lambda` of the quadrature rule
    TYPE(LineH1LagrangeFE_), POINTER :: ans
    !! pointer to the new, initialized element
  END FUNCTION obj_LineH1LagrangeFEPointer2
END INTERFACE LineH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `LineH1LagrangeFE_` objects
!
! Resets each element of `obj` and then deallocates the vector.
! If `obj` is not allocated, nothing happens.
! This is a specific procedure of the generic `FiniteElementDeallocate`.
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Ptr_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(LineH1LagrangeFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Allocatable finite element value vector to reset and deallocate.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Deallocates a vector of `LineH1LagrangeFEPointer_`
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
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(LineH1LagrangeFEPointer_), ALLOCATABLE, &
      INTENT(INOUT) :: obj(:)
    !! Allocatable pointer-wrapper vector; target allocations are not freed.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                               GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Evaluate reference cell shape data
!
! Computes the shape data of the line element on the reference element.
! It evaluates the Lagrange basis functions at the points of `quad`.
! It also evaluates their derivatives with respect to the reference
! coordinate and the quadrature weights.
!
! Call `GetQuadraturePoints` first to get `quad`. This routine does not map
! the data to the physical element. Use `GetGlobalElemShapeData` for that.
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[AbstractFE_]], [[LineH1LagrangeFE_:GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(LineH1LagrangeFE_), INTENT(INOUT) :: obj
    !! finite element object
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! shape data on the reference element
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! quadrature points on the reference element
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetLocalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Evaluate reference shape data at one end point of the line
!
! A facet of a line is one of its two end points. The routine evaluates
! the Lagrange basis functions of the cell at this point and stores them in
! `elemsd`. The facet itself has one function, with value 1. The routine
! stores it in `facetElemsd`.
!
! Both outputs have one quadrature point of weight 1.
!
! @note
! `localFaceNumber` fixes the point, so the routine does not read `quad`
! and `facetQuad`.
! @endnote
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/GetLocalFacetElemShapeData_test_1.F90)
!
! See also: [[LineH1LagrangeFE_:GetLocalElemShapeData]], [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalFacetElemShapeData( &
    obj, elemsd, facetElemsd, quad, facetQuad, localFaceNumber)
    CLASS(LineH1LagrangeFE_), INTENT(INOUT) :: obj
    !! finite element object
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! cell shape data at the end point
    TYPE(ElemShapedata_), INTENT(INOUT) :: facetElemsd
    !! facet shape data: one function at one point
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! facet quadrature point in cell coordinates; not used
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! facet quadrature point in facet coordinates; not used
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number, 1 or 2
  END SUBROUTINE obj_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetOrder@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Set the line Lagrange polynomial degree
!
! Sets the polynomial order of the line element.
! It also updates the total number of degrees of freedom.
!
! The order comes from the first argument present in this list:
! `cellOrder(1)`, `anisoOrder(1)`, `order`.
! The other arguments are not used for a line.
!
! @note
! Give at least one of `order`, `anisoOrder` and `cellOrder`.
! Only debug builds check this.
! @endnote
!
! Changes:
!   - 2026-12-17: `cellOrder` is used.
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_SetOrder_test_1.F90)
! - [test 2](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_SetOrder_test_2.F90)
!   with `cellOrder`
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(LineH1LagrangeFE_), INTENT(INOUT) :: obj
    !! finite element object
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! polynomial order
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! order per direction; uses only the first entry
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! cell order; uses only the first entry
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
!                                             GetGlobalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Map cell shape data to physical coordinates
!
! Maps the shape data of the reference element to the physical element.
! It uses the nodal coordinates `xij` and the geometry shape functions in
! `geoelemsd`. It computes the physical coordinates, the Jacobian and the
! derivatives of the basis functions with respect to the physical
! coordinate.
!
! Follow these steps.
!
! 1. Call `GetLocalElemShapeData` for `elemsd`.
! 2. Call `GetLocalElemShapeData` for the geometry element to fill
!    `geoelemsd`. Use the same quadrature points.
! 3. Call this routine.
!
! Examples
!
! - [test 1](|classes|LineH1LagrangeFE/examples/LineH1LagrangeFE_Shapes_test_1.F90)
!
! See also: [[AbstractFE_]], [[LineH1LagrangeFE_:GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(LineH1LagrangeFE_), INTENT(INOUT) :: obj
    !! finite element object
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! shape data; on input the reference data, on output the physical data
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the geometry, one column per node
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! geometry shape data at the same quadrature points as `elemsd`
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE LineH1LagrangeFE_Class
