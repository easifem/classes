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

MODULE FEFactoryUtility
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
IMPLICIT NONE
PRIVATE

PUBLIC :: FEFactory
PUBLIC :: OneDimFEFactory

!----------------------------------------------------------------------------
!                                                                 FEFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-20
! summary: Creates a finite element of a given shape and basis type.
!
! Allocates a new finite element and returns a pointer to it. The
! dynamic type depends on four inputs.
!
! 1. `elemType` gives the shape: line, triangle, quadrangle,
!    tetrahedron, hexahedron, prism or pyramid.
! 2. The first two letters of `baseContinuity` must be `"H1"`.
! 3. The first four letters of `baseInterpolation` select the basis:
!    `"LAGR"` for Lagrange, `"HIER"` or `"HEIR"` for hierarchical.
! 4. `isBrokenSpace` selects the discontinuous (DG) version of the type.
!
! Letter case and leading blanks do not matter. For example, a triangle
! with `"H1"` and `"Lagrange"` gives `TriangleH1LagrangeFE_`. With
! `isBrokenSpace` true it gives `TriangleH1DGLagrangeFE_`.
!
! The object is not initiated. The caller must initiate it and must
! deallocate the pointer.
!
! @note
! The routine does not support `baseContinuity="DG"`. To get a DG element,
! use `"H1"` and set `isBrokenSpace` to true.
! @endnote
!
! @warning
! For an unsupported `elemType`, `baseContinuity` or `baseInterpolation`,
! the routine does not allocate `ans`, and `ans` has no defined status.
! Debug builds raise an error; release builds do not.
! @endwarning
!
! Examples
!
! - [test 1](|classes|FEFactory/examples/FEFactory_test_1.F90)
! - [test 3](|classes|FEFactory/examples/FEFactory_test_3.F90)
!
! See also: [[FEFactoryUtility:FEFactory2]]

INTERFACE FEFactory
  MODULE FUNCTION FEFactory1(elemType, baseContinuity, baseInterpolation, &
                             isBrokenSpace) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, also known as element name
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! base continuity; it must start with `"H1"`
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! base interpolation; it starts with
    !! `"LAGR"` or `"HIER"` (or `"HEIR"`)
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isBrokenSpace
    !! if true, creates the discontinuous (broken space) version;
    !! default is false
    CLASS(AbstractFE_), POINTER :: ans
    !! new finite element, not initiated
  END FUNCTION FEFactory1
END INTERFACE FEFactory

!----------------------------------------------------------------------------
!                                                                 FEFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-20
! summary: Creates a finite element of a given shape from a TOML table.
!
! Reads the element settings from `table`. Then it allocates a new finite
! element and returns a pointer to it.
!
! The table keys are:
!
! - `baseContinuity`, default `"H1"`;
! - `baseInterpolation`, default `"LAGR"`;
! - `brokenSpace`, default `.FALSE.`; set it to true for a DG element.
!
! A missing key takes its default value. The type is then chosen as in
! [[FEFactoryUtility:FEFactory1]].
!
! Examples
!
! - [test 2](|classes|FEFactory/examples/FEFactory_test_2.F90)
!
! See also: [[FEFactoryUtility:FEFactory1]]

INTERFACE FEFactory
  MODULE FUNCTION FEFactory2(elemType, table) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, such as `TypeElemNameOpt%triangle`
    TYPE(toml_table), INTENT(INOUT) :: table
    !! TOML table with the settings
    CLASS(AbstractFE_), POINTER :: ans
    !! new finite element, not initiated
  END FUNCTION FEFactory2
END INTERFACE FEFactory

!----------------------------------------------------------------------------
!                                                            OneDimFEFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary: Creates a one-dimensional finite element from its basis type.
!
! Allocates a new one-dimensional finite element and returns a pointer
! to it. The first four letters of `baseInterpolation` select the type.
! Letter case and leading blanks do not matter.
!
! - `"LAGR"` gives `OneDimLagrangeFE_`.
! - `"HIER"` or `"HEIR"` gives `OneDimHierarchicalFE_`.
! - `"ORTH"` gives `OneDimOrthogonalFE_`.
!
! The object is not initiated. The caller must initiate it and must
! deallocate the pointer.
!
! @note
! One-dimensional elements have no discontinuous (DG) version. Give the
! base continuity to the `Initiate` method of the new element.
! @endnote
!
! @warning
! For any other `baseInterpolation`, the routine does not allocate
! `ans`, and `ans` has no defined status.
! Debug builds raise an error; release builds do not.
! @endwarning
!
! Changes:
!
! - 2026-12-17: removed the unused arguments `baseContinuity` and
!   `isBrokenSpace`.
!
! Examples
!
! - [test 1](|classes|FEFactory/examples/OneDimFEFactory_test_1.F90)
! - [test 3](|classes|FEFactory/examples/OneDimFEFactory_test_3.F90)
!
! See also: [[FEFactoryUtility:OneDimFEFactory2]]

INTERFACE OneDimFEFactory
  MODULE FUNCTION OneDimFEFactory1(baseInterpolation) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! base interpolation; it starts with
    !! `"LAGR"`,`"HIER"` (or `"HEIR"`) or `"ORTH"`
    CLASS(AbstractOneDimFE_), POINTER :: ans
    !! new finite element, not initiated
  END FUNCTION OneDimFEFactory1
END INTERFACE OneDimFEFactory

!----------------------------------------------------------------------------
!                                                            OneDimFEFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Creates a one-dimensional finite element from a TOML table.
!
! Reads `baseInterpolation` from `table`. Then it allocates a new
! one-dimensional finite element and returns a pointer to it.
!
! If the key is missing from `table`, the routine uses the default value
! from `TypeOneDimBasisOpt`, which is `"LAGR"`.
!
! The choice of the type follows [[FEFactoryUtility:OneDimFEFactory1]].
! The object is not initiated. The caller must deallocate the pointer.
!
! @note
! The routine does not read `baseContinuity`. The `ImportFromToml` method
! of the new element reads it.
! @endnote
!
! Changes:
!
! - 2026-12-17: the routine no longer reads `baseContinuity`.
!
! Examples
!
! - [test 2](|classes|FEFactory/examples/OneDimFEFactory_test_2.F90)
!
! See also: [[FEFactoryUtility:OneDimFEFactory1]]

INTERFACE OneDimFEFactory
  MODULE FUNCTION OneDimFEFactory2(table) RESULT(ans)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! TOML table with the key `baseInterpolation`
    CLASS(AbstractOneDimFE_), POINTER :: ans
    !! new finite element, not initiated
  END FUNCTION OneDimFEFactory2
END INTERFACE OneDimFEFactory

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE FEFactoryUtility
