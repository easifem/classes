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
! summary: HexahedronH1FE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding H1FE
! submodule.
!
MODULE HexahedronH1FE_Class
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT

IMPLICIT NONE

PRIVATE

PUBLIC :: HexahedronH1FE_
PUBLIC :: HexahedronH1FEPointer_

CHARACTER(*), PARAMETER :: modName = "HexahedronH1FE_Class"

!----------------------------------------------------------------------------
!                                                           HexahedronH1FE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: HexahedronH1FE finite element interfaces
!
! Base type of the H1 finite elements on a hexahedron. It extends
! `AbstractFE_` and adds no data components.
! The type is abstract. Use a concrete Lagrange or hierarchical type.
!
! @note
! The quadrature and interpolation point bindings of this type are not
! implemented yet. Each one only raises an under-development error in a
! DEBUG build.
! @endnote
!
TYPE, ABSTRACT, EXTENDS(AbstractFE_) :: HexahedronH1FE_
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: GetQuadraturePoints => &
    obj_GetQuadraturePoints
  !! Get Quadrature Points (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetFacetQuadraturePoints => obj_GetFacetQuadraturePoints
  !! Get Facet Quadrature Points (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: SetQuadratureOrder => &
    obj_SetQuadratureOrder
  !! Set Quadrature Order (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: SetQuadratureType => &
    obj_SetQuadratureType
  !! Set Quadrature Type (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: GetInterpolationPoints => &
    obj_GetInterpolationPoints
  !! Get Interpolation Points (WIP).
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetTotalInterpolationPoints => obj_GetTotalInterpolationPoints
  !! Get Total Interpolation Points (WIP).
END TYPE HexahedronH1FE_

!----------------------------------------------------------------------------
!                                                    HexahedronH1FEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Nullable HexahedronH1FE pointer wrapper
!
! Holds a pointer to a `HexahedronH1FE_`. It is useful for arrays of
! pointers.
! The wrapper does not own its target. Keep another reference to the
! target if you must deallocate it.
!
TYPE :: HexahedronH1FEPointer_
  CLASS(HexahedronH1FE_), POINTER :: ptr => NULL()
  !! pointer to the element; null by default
END TYPE HexahedronH1FEPointer_

!----------------------------------------------------------------------------
!                                                 GetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the quadrature points of the cell (not implemented)
!
! This routine is not implemented yet.
! In a DEBUG build it raises an under-development error.
! In other builds it does nothing, and `quad` stays unchanged.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Hexahedron/HexahedronH1LagrangeFE_BaseGetQuadraturePoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetQuadraturePoints(obj, quad)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points of the cell. Not set yet.
  END SUBROUTINE obj_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                  GetFacetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the quadrature points of a facet (not implemented)
!
! This routine is not implemented yet.
! In a DEBUG build it raises an under-development error.
! In other builds it does nothing, and `quad` and `facetQuad` stay unchanged.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Hexahedron/HexahedronH1LagrangeFE_BaseGetFacetQuadraturePoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetFacetQuadraturePoints(obj, quad, facetQuad, &
                                                 localFaceNumber)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points of the cell, restricted to the facet. Not set yet.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: facetQuad
    !! Quadrature points in the facet reference coordinates. Not set yet.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! Local face number, starting from 1. Not used yet.
  END SUBROUTINE obj_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Sets the quadrature order (not implemented)
!
! This routine is not implemented yet.
! In a DEBUG build it raises an under-development error.
! In other builds it does nothing, and the quadrature order stays unchanged.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Hexahedron/HexahedronH1LagrangeFE_BaseSetQuadratureOrder_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureOrder(obj, order, order1, order2, order3)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! Quadrature orders, one per direction. Not used yet.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order1
    !! Quadrature order in direction 1. Not used yet.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order2
    !! Quadrature order in direction 2. Not used yet.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order3
    !! Quadrature order in direction 3. Not used yet.
  END SUBROUTINE obj_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetQuadratureType@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Sets the quadrature type (not implemented)
!
! This routine is not implemented yet.
! In a DEBUG build it raises an under-development error.
! In other builds it does nothing, and the quadrature type stays unchanged.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Hexahedron/HexahedronH1LagrangeFE_BaseSetQuadratureType_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2, quadratureType3)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! Quadrature types, one per direction. Not used yet.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! Quadrature type in direction 1. Not used yet.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! Quadrature type in direction 2. Not used yet.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType3
    !! Quadrature type in direction 3. Not used yet.
  END SUBROUTINE obj_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetTotalInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-05
! summary: Returns the number of interpolation points (not implemented)
!
! This routine is not implemented yet.
! In a DEBUG build it raises an under-development error.
! In other builds it does nothing, and `ans` is not set.
!
! @warning
! Do not use the result of this routine. It is undefined.
! @endwarning
!
! Returns:
!   ans : INTEGER(I4B) - number of interpolation points
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Hexahedron/HexahedronH1LagrangeFE_BaseGetTotalInterpolationPoints_test_1.F90)
!
! See also: [[AbstractFE_]]

INTERFACE
  MODULE FUNCTION obj_GetTotalInterpolationPoints( &
    obj, order, ipType) RESULT(ans)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Polynomial order. Not used yet.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point type. Not used yet.
    INTEGER(I4B) :: ans
    !! Number of interpolation points; undefined for now.
  END FUNCTION obj_GetTotalInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetInterpolationPoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-05
! summary: Gets the interpolation points of the hexahedron (WIP)
!
! Should write the physical coordinates of the interpolation points
! to `ans(1:nrow, 1:ncol)`.
! This is not implemented yet.
!
! In a DEBUG build, it raises an under-development error.
! In other builds, it does nothing, and `ans`, `nrow` and `ncol` are
! not set.
!
! Examples
!
! - [test 1](|classes|H1FE/examples/Hexahedron/HexahedronH1LagrangeFE_BaseGetInterpolationPoints_test_1.F90)
!
! See also: [[AbstractFE_:GetInterpolationPoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetInterpolationPoints( &
    obj, xij, ans, nrow, ncol, order, ipType, alpha, beta, lambda)
    CLASS(HexahedronH1FE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Physical geometry-node coordinates; coordinate directions are rows.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Coordinate output; use ans(1:nrow,1:ncol); supply enough buffer space.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of active coordinate rows written to ans.
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of active coordinate columns written to ans.
    INTEGER(I4B), INTENT(IN) :: order(:)
    !! Polynomial degree; scalar or directional input as declared.
    INTEGER(I4B), INTENT(IN) :: ipType(:)
    !! Interpolation point type code; use TypeInterpolationOpt constants.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! Jacobi alpha parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! Jacobi beta parameters by reference direction.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! Ultraspherical parameters by reference direction.
  END SUBROUTINE obj_GetInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE HexahedronH1FE_Class
