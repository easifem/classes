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

MODULE OneDimQuadratureOpt_Class
USE GlobalData, ONLY: I4B, DFP, LGT
USE String_Class, ONLY: String
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE TxtFile_Class, ONLY: TxtFile_
USE tomlf, ONLY: toml_table

IMPLICIT NONE

PRIVATE

PUBLIC :: OneDimQuadratureOpt_
PUBLIC :: TypeOneDimQuadratureOpt

!----------------------------------------------------------------------------
!                                                       OneDimQuadratureOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-18
! summary: Quadrature options in 1D
!
! Holds the options that define a quadrature rule on a line.
! Either the order or the number of points defines the rule.
! The flags `isOrder` and `isNips` tell which one is in use.
!
! The components are private.
! Use the type-bound procedures to read and change them.
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/Initiate_test_1.F90)
! - [test 2](|classes|OneDimQuadratureOpt/examples/Initiate_test_2.F90)
!
! See also: [[OneDimQuadratureOpt_:Initiate]],
! [[OneDimQuadratureOpt_:GetQuadraturePoints]]

TYPE :: OneDimQuadratureOpt_
  PRIVATE
  LOGICAL(LGT) :: isOrder = .FALSE.
  !! true if `order` defines the quadrature

  LOGICAL(LGT) :: isNips = .FALSE.
  !! true if `nips` defines the quadrature

  INTEGER(I4B) :: quadratureType = ipopt%GaussLegendre
  !! quadrature type, the default is Gauss-Legendre

  INTEGER(I4B) :: order = 0_I4B
  !! order of accuracy of the quadrature

  INTEGER(I4B) :: nips(1) = 0_I4B
  !! number of integration points

  REAL(DFP) :: alpha = 0.0_DFP
  !! alpha parameter for Jacobi polynomials

  REAL(DFP) :: beta = 0.0_DFP
  !! beta parameter for Jacobi polynomials

  REAL(DFP) :: lambda = 0.5_DFP
  !! lambda parameter for Ultraspherical polynomials

  REAL(DFP) :: refelemCoord(1, 2) = RESHAPE([-1.0_DFP, 1.0_DFP], [1, 2])
  !! end points of the reference element, the default is -1 and 1

  CHARACTER(128) :: quadratureType_char = "GAUSSLEGENDRE"
  !! name of the quadrature type

  CHARACTER(1) :: refelemDomain = "B"
  !! reference element domain, the default is "B".
  !! It takes one of these values:
  !! - `"U"` for the unit domain
  !! - `"B"` for the biunit domain

CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: Copy => obj_Copy
  !! Copy the options from another object
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the content of the object
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Set the parameters
  PROCEDURE, PUBLIC, PASS(obj) :: GetParam => obj_GetParam
  !! Get the parameters
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Intiate by using parameters directly
  PROCEDURE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import from toml table
  PROCEDURE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import from toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, &
    ImportFromToml2
  PROCEDURE, PUBLIC :: DEALLOCATE => obj_Deallocate
  !! Deallocate the object
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalQuadraturePoints => &
    obj_GetTotalQuadraturePoints
  !! Get total number of quadrature points
  PROCEDURE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set the order of quadrature,
  !! sets `isOrder` to true and `isNips` to false
  PROCEDURE, PUBLIC, PASS(obj) :: SetNips => obj_SetNips
  !! Set the number of quadrature points,
  !! sets `isNips` to true and `isOrder` to false
  PROCEDURE, PUBLIC, PASS(obj) :: SetQuadratureType => obj_SetQuadratureType
  !! Set the quadrature type
  PROCEDURE, PUBLIC, PASS(obj) :: GetQuadraturePoints => &
    obj_GetQuadraturePoints
  !! Get quadrature points
  PROCEDURE, PUBLIC, PASS(obj) :: GetQuadratureOrder => &
    obj_GetQuadratureOrder
  !! Get quadrature order
END TYPE OneDimQuadratureOpt_

!----------------------------------------------------------------------------
!                                                    TypeOneDimQuadratureOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Default value of `OneDimQuadratureOpt_`
!
! A constant of `OneDimQuadratureOpt_` that holds the default options.
! Its `isOrder` and `isNips` are false.
! `Deallocate` and `ImportFromToml` use it to reset an object.
!
! Changes:
!   - 2026-12-16: It is a `PARAMETER`, it was a variable
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/TypeOneDimQuadratureOpt_test_1.F90)

TYPE(OneDimQuadratureOpt_), PARAMETER :: TypeOneDimQuadratureOpt = &
                                         OneDimQuadratureOpt_()

!----------------------------------------------------------------------------
!                                                                       Copy
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Copy the content from obj2 to obj
!
! Copies every option of `obj2` into `obj`.
! This includes the flags `isOrder` and `isNips`.
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/Copy_test_1.F90)
!
! See also: [[OneDimQuadratureOpt_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(OneDimQuadratureOpt_), INTENT(INOUT) :: obj
    !! the object that receives the options
    CLASS(OneDimQuadratureOpt_), INTENT(IN) :: obj2
    !! the object to copy from
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Display the content of the object
!
! Prints `msg`, then the options of the object.
! If `msg` is absent, it prints the options without a header.
!
! Changes:
!   - 2026-12-16: `msg` can be absent
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/Display_test_1.F90)
! - [test 2](|classes|OneDimQuadratureOpt/examples/Display_test_2.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(OneDimQuadratureOpt_), INTENT(IN) :: obj
    !! the object to display
    CHARACTER(*), INTENT(IN), OPTIONAL :: msg
    !! message printed before the content
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
    !! unit number for writing
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                                SetParam
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-05
! summary: Sets the parameters for 1D quadrature options
!
! Sets each option that you pass.
! The other options keep their current values.
!
! If `quadratureType` is present, this also updates the type name.
! If `order` is present, `isOrder` becomes true and `isNips` false.
! If `nips` is present, `isNips` becomes true and `isOrder` false.
!
! @note
! If both `order` and `nips` are present, `nips` defines the quadrature.
! The object still stores the value of `order`.
! @endnote
!
! Changes:
!   - 2026-12-16: `order` and `nips` reset the flag of the other one
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/SetParam_test_1.F90)
! - [test 2](|classes|OneDimQuadratureOpt/examples/SetParam_test_2.F90)
!
! See also: [[OneDimQuadratureOpt_:GetParam]],
! [[OneDimQuadratureOpt_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_SetParam( &
    obj, quadratureType, order, nips, alpha, beta, lambda, refelemCoord, &
    refelemDomain)
    CLASS(OneDimQuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to modify
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType, order, nips
    !! `quadratureType` is the quadrature type
    !! `order` is the order of accuracy
    !! `nips` is the number of integration points
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda, &
                                       refelemCoord(:, :)
    !! `alpha` and `beta` are the Jacobi parameters
    !! `lambda` is the ultraspherical parameter
    !! `refelemCoord` holds the reference element end points,
    !! the routine reads the block `refelemCoord(1:1, 1:2)`
    CHARACTER(1), OPTIONAL, INTENT(IN) :: refelemDomain
    !! reference domain, "U" for unit or "B" for biunit
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary:  Initiate OneDimQuadratureOpt_
!
! Resets `obj` to its default values, then sets the options given.
! Options that are absent keep their default values.
!
! Giving `order` or `nips` also sets `isOrder` or `isNips` to true.
! Then `isOrder` and `isNips`, when present, overwrite those flags.
!
! @note
! The routine never leaves both flags true.
! If both would be true, `nips` defines the quadrature.
! The exception is a call with `isOrder` and without `isNips`.
! Then `order` defines the quadrature.
! @endnote
!
! Changes:
!   - 2026-12-16: `isOrder` and `isNips` are never both true
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/Initiate_test_1.F90)
! - [test 2](|classes|OneDimQuadratureOpt/examples/Initiate_test_2.F90)
! - [test 3](|classes|OneDimQuadratureOpt/examples/Initiate_test_3.F90)
!
! See also: [[OneDimQuadratureOpt_:SetParam]],
! [[OneDimQuadratureOpt_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate( &
    obj, quadratureType, order, nips, alpha, beta, lambda, isOrder, isNips, &
    refelemCoord, refelemDomain)
    CLASS(OneDimQuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to initiate
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureType
    !! quadrature type
    INTEGER(I4B), INTENT(IN), OPTIONAL :: order
    !! order of accuracy
    INTEGER(I4B), INTENT(IN), OPTIONAL :: nips
    !! number of integration points
    REAL(DFP), INTENT(IN), OPTIONAL :: alpha
    !! alpha parameter of the Jacobi polynomials
    REAL(DFP), INTENT(IN), OPTIONAL :: beta
    !! beta parameter of the Jacobi polynomials
    REAL(DFP), INTENT(IN), OPTIONAL :: lambda
    !! lambda parameter of the ultraspherical polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isOrder
    !! true if `order` defines the quadrature
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isNips
    !! true if `nips` defines the quadrature
    REAL(DFP), OPTIONAL, INTENT(IN) :: refelemCoord(:, :)
    !! reference element end points,
    !! the routine reads the block `refelemCoord(1:1, 1:2)`
    CHARACTER(1), OPTIONAL, INTENT(IN) :: refelemDomain
    !! reference domain, "U" for unit or "B" for biunit
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                              GetParam
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-19
! summary: Get the parameters of the 1D quadrature
!
! Returns the options that are present in the call.
!
! @note
! `order` and `nips` return the stored values.
! They do not tell which of the two defines the quadrature.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/GetParam_test_1.F90)
!
! See also: [[OneDimQuadratureOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_GetParam( &
    obj, quadratureType, order, nips, alpha, beta, lambda, refelemCoord, &
    refelemDomain)
    CLASS(OneDimQuadratureOpt_), INTENT(in) :: obj
    !! the object to read
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: quadratureType, order, nips
    !! `quadratureType` is the quadrature type
    !! `order` is the order of accuracy
    !! `nips` is the number of integration points
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alpha, beta, lambda
    !! `alpha` and `beta` are the Jacobi parameters
    !! `lambda` is the ultraspherical parameter
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: refelemCoord(:, :)
    !! reference element end points, at least 1 row and 2 columns,
    !! the routine fills the block `refelemCoord(1:1, 1:2)`
    CHARACTER(1), OPTIONAL, INTENT(OUT) :: refelemDomain
    !! reference domain, "U" for unit or "B" for biunit
  END SUBROUTINE obj_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary: Import data from toml table
!
! Resets `obj` to its default values, then reads the options from `table`.
! A key that is missing keeps its default value.
!
! The keys are:
!
! - `quadratureType`, a string such as `"GaussLegendre"`
! - `order`, the order of accuracy
! - `nips`, the number of integration points
! - `alpha` and `beta`, the Jacobi parameters
! - `lambda`, the ultraspherical parameter
! - `refelemDomain`, `"Unit"` or `"Biunit"`
! - `refelemCoord`, the end points, such as `[[0.0, 2.0]]`
!
! `refelemCoord` must have one row with two values.
! Another shape is an error in debug builds.
! An unknown name in `quadratureType` is also an error in debug builds.
!
! `isOrder` becomes true when the key `order` is present.
! `isNips` becomes true when the key `nips` is present.
! If both keys are present, `nips` defines the quadrature and `isOrder`
! is false.
!
! The routine uses the first letter of `refelemDomain`, in any case.
! The object stores it as `"U"` or `"B"`.
!
! @note
! If `refelemCoord` is absent, the end points follow `refelemDomain`.
! They are 0 and 1 for `"Unit"`, and -1 and 1 for `"Biunit"`.
! If `refelemCoord` is present, it sets the end points.
! @endnote
!
! Changes:
!   - 2026-12-16: The key `refelemDomain` sets the domain and the default
!     end points
!   - 2026-12-16: `nips` wins when the table has both `order` and `nips`
!   - 2026-12-16: The object stores the type name in upper case, and debug
!     builds check the shape of `refelemCoord`
!   - 2026-12-23: Debug builds check the name in `quadratureType`
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/ImportFromToml_test_1.F90)
! - [test 3](|classes|OneDimQuadratureOpt/examples/ImportFromToml_test_3.F90)
! - [test 4](|classes|OneDimQuadratureOpt/examples/ImportFromToml_test_4.F90)
! - [test 5](|classes|OneDimQuadratureOpt/examples/ImportFromToml_test_5.F90)
! - [test 6](|classes|OneDimQuadratureOpt/examples/ImportFromToml_test_6.F90)
!   with an unknown name
!
! See also: [[OneDimQuadratureOpt_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(OneDimQuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to fill
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table that holds the options
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary:  Import quadrature options from a toml file
!
! Reads the toml file, finds the table called `tomlName`, and imports
! the options from it.
! The file comes from `afile` or from `filename`.
! The table has the same keys as in [[OneDimQuadratureOpt_:ImportFromToml1]].
!
! If `printToml` is true, the routine prints the table on the screen.
!
! Changes:
!   - 2026-12-16: `printToml` prints the table, it had no effect before
!
! Examples
!
! - [test 2](|classes|OneDimQuadratureOpt/examples/ImportFromToml_test_2.F90)
!   reads `ImportFromToml_test_2.toml`
! - [test 5](|classes|OneDimQuadratureOpt/examples/ImportFromToml_test_5.F90)
!   uses `printToml`
!
! See also: [[OneDimQuadratureOpt_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml)
    CLASS(OneDimQuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to fill
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the table that holds the options
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! an open toml file
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file, used when `afile` is absent
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the table on the screen, the default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                               Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary:  Deallocate the object
!
! Resets every option of `obj` to its default value.
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/Deallocate_test_1.F90)
!
! See also: [[OneDimQuadratureOpt_:Copy]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(OneDimQuadratureOpt_), INTENT(inout) :: obj
    !! the object to reset
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetTotalQuadraturePoints
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-21
! summary: Get the total number of quadrature points
!
! Returns the number of quadrature points defined by the options.
!
! 1. If `isNips` is true, it returns `nips`.
! 2. Otherwise it computes the number of points from the order and the
!    quadrature type.
!
! @note
! Set either the order or the number of points before the call.
! A call with neither of them is an error in debug builds.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - total number of quadrature points
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/GetTotalQuadraturePoints_test_1.F90)
!
! See also: [[OneDimQuadratureOpt_:SetOrder]],
! [[OneDimQuadratureOpt_:SetNips]]

INTERFACE
  MODULE FUNCTION obj_GetTotalQuadraturePoints(obj) RESULT(ans)
    CLASS(OneDimQuadratureOpt_), INTENT(IN) :: obj
    !! the quadrature options
    INTEGER(I4B) :: ans
    !! total number of quadrature points
  END FUNCTION obj_GetTotalQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-21
! summary: Set the order of quadrature
!
! Sets the order of accuracy of the quadrature.
! It sets `isOrder` to true and `isNips` to false.
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/SetOrder_test_1.F90)
!
! See also: [[OneDimQuadratureOpt_:SetNips]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder(obj, order)
    CLASS(OneDimQuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to modify
    INTEGER(I4B), INTENT(IN) :: order
    !! order of accuracy
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetNips@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-21
! summary: Set the number of quadrature points
!
! Sets the number of integration points of the quadrature.
! It sets `isNips` to true and `isOrder` to false.
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/SetNips_test_1.F90)
!
! See also: [[OneDimQuadratureOpt_:SetOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetNips(obj, nips)
    CLASS(OneDimQuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to modify
    INTEGER(I4B), INTENT(IN) :: nips
    !! number of integration points
  END SUBROUTINE obj_SetNips
END INTERFACE

!----------------------------------------------------------------------------
!                                                SetQuadratureType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-21
! summary: Set the quadrature type
!
! Sets the quadrature type and its name.
! If `alpha`, `beta` or `lambda` is present, it sets that parameter too.
! Parameters that are absent keep their current values.
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/SetQuadratureType_test_1.F90)
!
! See also: [[OneDimQuadratureOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureType( &
    obj, quadratureType, alpha, beta, lambda)
    CLASS(OneDimQuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to modify
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! quadrature type
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! `alpha` and `beta` are the Jacobi parameters
    !! `lambda` is the ultraspherical parameter
  END SUBROUTINE obj_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetQuadraturePoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-21
! summary:  Get the quadrature points
!
! Computes the quadrature points of `obj` and stores them in `quad`.
! The quadrature type, `alpha`, `beta`, `lambda` and the reference
! element coordinates come from `obj`.
!
! The number of points is the value of `nips` if `isNips` is true.
! Otherwise it follows from `order`.
!
! @note
! Set the order or the number of points before the call.
! Use [[OneDimQuadratureOpt_:SetOrder]] or
! [[OneDimQuadratureOpt_:SetNips]] for this.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/GetQuadraturePoints_test_1.F90)
!
! See also: [[OneDimQuadratureOpt_:GetTotalQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetQuadraturePoints(obj, quad)
    CLASS(OneDimQuadratureOpt_), INTENT(IN) :: obj
    !! the quadrature options
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! the quadrature points, `quad%points` has 2 rows
    !! and one column for each point
  END SUBROUTINE obj_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetQuadratureOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-21
! summary:  Get the quadrature order
!
! Returns the order of accuracy of the quadrature.
! If `isOrder` is false, it returns 0, even when you gave `nips`.
!
! Returns:
!   ans : INTEGER(I4B) - the quadrature order, or 0
!
! Examples
!
! - [test 1](|classes|OneDimQuadratureOpt/examples/GetQuadratureOrder_test_1.F90)
!
! See also: [[OneDimQuadratureOpt_:SetOrder]]

INTERFACE
  MODULE FUNCTION obj_GetQuadratureOrder(obj) RESULT(ans)
    CLASS(OneDimQuadratureOpt_), INTENT(IN) :: obj
    !! the quadrature options
    INTEGER(I4B) :: ans
    !! the quadrature order
  END FUNCTION obj_GetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE OneDimQuadratureOpt_Class
