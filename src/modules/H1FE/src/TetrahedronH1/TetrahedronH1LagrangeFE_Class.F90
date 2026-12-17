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
! summary: TetrahedronH1LagrangeFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1FE
! submodule.
!
MODULE TetrahedronH1LagrangeFE_Class
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE TetrahedronH1FE_Class, ONLY: TetrahedronH1FE_
IMPLICIT NONE
PRIVATE

PUBLIC :: TetrahedronH1LagrangeFE_
PUBLIC :: TetrahedronH1LagrangeFEPointer_
PUBLIC :: TetrahedronH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                                    TetrahedronH1LagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: TetrahedronH1LagrangeFE finite element interfaces
!
! H1 Lagrange finite element on a tetrahedron.
! It extends `TetrahedronH1FE_` and adds no data components.
! It overrides `GetLocalElemShapeData`, `GetGlobalElemShapeData` and
! `SetOrder`. These three routines are placeholders and are not
! implemented yet. In DEBUG mode each one raises an "under development"
! error.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Tetrahedron/TetrahedronH1LagrangeFE_EmptyConstructor_test_1.F90)
!
TYPE, EXTENDS(TetrahedronH1FE_) :: TetrahedronH1LagrangeFE_
CONTAINS
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Get Local Elem Shape Data (WIP).
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetGlobalElemShapeData => &
    obj_GetGlobalElemShapeData
  !! Get Global Elem Shape Data (WIP).
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set Order (WIP).
END TYPE TetrahedronH1LagrangeFE_

!----------------------------------------------------------------------------
!                                             TetrahedronH1LagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable TetrahedronH1LagrangeFE pointer wrapper
!
! Holds a pointer to a `TetrahedronH1LagrangeFE_`. It is useful for
! arrays of pointers.
! The wrapper does not own its target. Keep another reference to the
! target if you must deallocate it.
!
TYPE :: TetrahedronH1LagrangeFEPointer_
  CLASS(TetrahedronH1LagrangeFE_), POINTER :: ptr => NULL()
  !! pointer to the element; null by default
END TYPE TetrahedronH1LagrangeFEPointer_

!----------------------------------------------------------------------------
!                                      TetrahedronH1LagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocates an empty `TetrahedronH1LagrangeFE_` and returns a pointer
!
! Allocates a new `TetrahedronH1LagrangeFE_` and returns a pointer to it.
! The element is not initiated.
!
! @note
! The caller owns the pointer. Call `ans%DEALLOCATE()` to reset the
! element. Then free it with the intrinsic `DEALLOCATE`.
! @endnote
!
! Returns:
!   ans : TYPE(TetrahedronH1LagrangeFE_), POINTER - the new element
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Tetrahedron/TetrahedronH1LagrangeFE_EmptyConstructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TetrahedronH1LagrangeFEPointer
  MODULE FUNCTION obj_TetrahedronH1LagrangeFEPointer1() RESULT(ans)
    TYPE(TetrahedronH1LagrangeFE_), POINTER :: ans
    !! Allocated finite element target returned to the caller.
  END FUNCTION obj_TetrahedronH1LagrangeFEPointer1
END INTERFACE TetrahedronH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                      TetrahedronH1LagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Allocates and initiates a `TetrahedronH1LagrangeFE_`
!
! Allocates a new scalar finite element and initiates it.
!
! The element has the topology `Tetrahedron`, the continuity `"H1"` and
! the basis family `"Lagrange"`. The routine reads `quadratureOrder` as
! the accuracy order of the quadrature rule. It reads the first entry of
! each quadrature array.
!
! @note
! The caller owns the pointer. Call `ans%DEALLOCATE()` to reset the
! element. Then free it with the intrinsic `DEALLOCATE`.
! @endnote
!
! Returns:
!   ans : `TYPE(TetrahedronH1LagrangeFE_), POINTER` - the new element
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Tetrahedron/TetrahedronH1LagrangeFE_Constructor_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE TetrahedronH1LagrangeFEPointer
  MODULE FUNCTION obj_TetrahedronH1LagrangeFEPointer2( &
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
    !! polynomial basis types
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi parameter `alpha` of the basis
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi parameter `beta` of the basis
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! ultraspherical parameter `lambda` of the basis
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
    !! cell orientation flags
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
    TYPE(TetrahedronH1LagrangeFE_), POINTER :: ans
    !! pointer to the new, initiated element
  END FUNCTION obj_TetrahedronH1LagrangeFEPointer2
END INTERFACE TetrahedronH1LagrangeFEPointer

!----------------------------------------------------------------------------
!                                               GetLocalElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Gets the shape data in the reference element (placeholder)
!
! This routine is a placeholder. It is not implemented yet.
! It does not change `elemsd`.
! In DEBUG mode it raises an "under development" error.
!
! @note
! The test below calls the placeholder. It fails until the routine is
! implemented.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Tetrahedron/TetrahedronH1LagrangeFE_GetLocalElemShapeData_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(TetrahedronH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Cell shape data, or cell traces at a facet quadrature rule.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Cell quadrature, or reference cell points restricted to a facet.
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Sets the polynomial order of the element (placeholder)
!
! This routine is a placeholder. It is not implemented yet.
! It does not change the order of `obj`.
! In DEBUG mode it raises an "under development" error.
!
! @note
! The test below calls the placeholder. It fails until the routine is
! implemented.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Tetrahedron/TetrahedronH1LagrangeFE_SetOrder_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder( &
    obj, order, anisoOrder, cellOrder, faceOrder, edgeOrder, tCell, tFace, &
    tEdge, errCheck)
    CLASS(TetrahedronH1LagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Polynomial degree; scalar or directional input as declared.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: anisoOrder(:)
    !! Anisotropic approximation orders by reference direction.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
    !! Cell approximation degrees; counts and broadcasting follow `BasisOpt_`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
    !! Facet approximation degrees; three rows and one column per facet.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
    !! Approximation orders on the edges.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tCell
    !! Active size of cell order or orientation data.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tFace
    !! Active number of face columns.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: tEdge
    !! Active size of edge data.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: errCheck
    !! Optional DEBUG validation control forwarded where supported.
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetGlobalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Gets the shape data in the physical element (placeholder)
!
! This routine is a placeholder. It is not implemented yet.
! It does not change `elemsd`.
! In DEBUG mode it raises an "under development" error.
!
! @note
! The test below calls the placeholder. It fails until the routine is
! implemented.
! @endnote
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Tetrahedron/TetrahedronH1LagrangeFE_GetGlobalElemShapeData_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(TetrahedronH1LagrangeFE_), INTENT(INOUT) :: obj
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
!
!----------------------------------------------------------------------------

END MODULE TetrahedronH1LagrangeFE_Class
