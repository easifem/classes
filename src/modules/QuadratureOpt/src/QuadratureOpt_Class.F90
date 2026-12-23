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

MODULE QuadratureOpt_Class
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_

IMPLICIT NONE

PRIVATE

PUBLIC :: QuadratureOpt_
PUBLIC :: DefaultQuadratureOpt

!----------------------------------------------------------------------------
!                                                       QuadratureOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-18
! summary: Quadrature options

TYPE :: QuadratureOpt_
  PRIVATE
  LOGICAL(LGT) :: isInit = .FALSE.
  !! Is the object initialized?
  LOGICAL(LGT) :: isHomogeneous = .FALSE.
  !! Does all direction have same quadrature type
  !! In this case all entries of an array have same value

  LOGICAL(LGT) :: isOrder = .FALSE.
  !! is order specified?

  LOGICAL(LGT) :: isNips = .FALSE.
  !! is number of integration points specified?

  LOGICAL(LGT) :: isRefelemCoord = .FALSE.
  !! is `refelemCoord` specified?
  !! If not, the vertices follow from `refelemDomain`

  INTEGER(I4B) :: topoType = 0_I4B
  !! Element topology name
  !! Line, Triangle, Quadrangle, Tetrahedron, Hexahedron, Prism, Pyramid

  INTEGER(I4B) :: nsd = 0_I4B
  !! number of spatial dimensions

  INTEGER(I4B) :: xidim = 0_I4B
  !! xi dimension of the element

  INTEGER(I4B) :: quadratureType(3) = ipopt%GaussLegendre
  !! quadrature type

  REAL(DFP) :: alpha(3) = 0.0_DFP
  !! alpha parameter for Jacobi polynomials

  REAL(DFP) :: beta(3) = 0.0_DFP
  !! beta parameter for Jacobi polynomials

  REAL(DFP) :: lambda(3) = 0.5_DFP
  !! lambda parameter for Ultraspherical polynomials

  REAL(DFP) :: refelemCoord(3, 8) = 0.0_DFP
  !! coordinate of reference element

  INTEGER(I4B) :: order(3) = 0_I4B
  !! order of accuracy of the quadrature

  INTEGER(I4B) :: nips(3) = 0_I4B
  !! number of integration points

  CHARACTER(128) :: quadratureType_char(3) = "GAUSSLEGENDRE"
  !! quadrature type

  CHARACTER(1) :: refelemDomain = "B"
  !! String name for reference element domain.
  !! It can take following values:
  !! - UNIT "U"
  !! - BIUNIT "B"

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

  PROCEDURE, PUBLIC, PASS(obj) :: Line_GetQuadraturePoints
  !! Get quadrature points on line

  PROCEDURE, PUBLIC, PASS(obj) :: Triangle_GetQuadraturePoints
  !! Get quadrature points on triangle

  PROCEDURE, PUBLIC, PASS(obj) :: Quadrangle_GetQuadraturePoints
  !! Get quadrature points on quadrangle

  PROCEDURE, PUBLIC, PASS(obj) :: Tetrahedron_GetQuadraturePoints
  !! Get quadrature points on tetrahedron

  PROCEDURE, PUBLIC, PASS(obj) :: Hexahedron_GetQuadraturePoints
  !! Get quadrature points on hexahedron

  PROCEDURE, PUBLIC, PASS(obj) :: Line_GetFacetQuadraturePoints
  !! Get quadrature points on line and local face of line

  PROCEDURE, PUBLIC, PASS(obj) :: Triangle_GetFacetQuadraturePoints
  !! Get quadrature points on triangle and local facet of triangle

  PROCEDURE, PUBLIC, PASS(obj) :: Quadrangle_GetFacetQuadraturePoints
  !! Get quadrature points on quadrangle and local facet of quadrangle

  PROCEDURE, PUBLIC, PASS(obj) :: Tetrahedron_GetFacetQuadraturePoints
  !! Get quadrature points on tetrahedron and local facet of tetrahedron

  PROCEDURE, PUBLIC, PASS(obj) :: Hexahedron_GetFacetQuadraturePoints
  !! Get quadrature points on hexahedron and local facet of hexahedron

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetTotalQuadraturePoints => obj_GetTotalQuadraturePoints

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetRefElemCoord => &
    obj_SetRefElemCoord
  !! Set the quadrature type
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetQuadratureType => &
    obj_SetQuadratureType
  !! Set the quadrature type
  PROCEDURE, PUBLIC, PASS(obj) :: Line_SetQuadratureType
  !! Set the quadrature type on line
  PROCEDURE, PUBLIC, PASS(obj) :: Triangle_SetQuadratureType
  !! Set the quadrature type on triangle
  PROCEDURE, PUBLIC, PASS(obj) :: Quadrangle_SetQuadratureType
  !! Set the quadrature type on Quadrangle
  PROCEDURE, PUBLIC, PASS(obj) :: Tetrahedron_SetQuadratureType
  !! Set the quadrature type on tetrahedron
  PROCEDURE, PUBLIC, PASS(obj) :: Hexahedron_SetQuadratureType
  !! Set the quadrature type on hexahedron

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set the order of accuracy

  PROCEDURE, PUBLIC, PASS(obj) :: Line_SetOrder
  !! Set the order of quadrature on line
  PROCEDURE, PUBLIC, PASS(obj) :: Triangle_SetOrder
  !! Set the order of quadrature on triangle
  PROCEDURE, PUBLIC, PASS(obj) :: Quadrangle_SetOrder
  !! Set the order of quadrature on Quadrangle
  PROCEDURE, PUBLIC, PASS(obj) :: Tetrahedron_SetOrder
  !! Set the order of quadrature on tetrahedron
  PROCEDURE, PUBLIC, PASS(obj) :: Hexahedron_SetOrder
  !! Set the order of quadrature on hexahedron

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetNips => obj_SetNips
  !! Set the number of integration points
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetAlpha => obj_SetAlpha
  !! Set the alpha parameter
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetBeta => obj_SetBeta
  !! Set the beta parameter
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetLambda => obj_SetLambda
  !! Set the lambda parameter
END TYPE QuadratureOpt_

!----------------------------------------------------------------------------
!                                                        DefaultQuadratureOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Constant that holds the default values of `QuadratureOpt_`
!
! Every component has its default value.
! `Deallocate` copies this constant into the object.
! The toml import uses these values for keys that are missing.
!
! `TypeQuadratureOpt` of `BaseType` is a different constant.
! It holds the codes of the quadrature types.
!
! Changes:
!   - 2026-12-16: Renamed from `TypeQuadratureOpt` and made a constant
!
! Examples
!
! - [test 2](|classes|QuadratureOpt/examples/Deallocate_test_2.F90)
!
! See also: [[QuadratureOpt_:Deallocate]]

TYPE(QuadratureOpt_), PARAMETER :: DefaultQuadratureOpt = QuadratureOpt_()

!----------------------------------------------------------------------------
!                                                                Copy@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Copy the content from obj2 to obj
!
! Copies every component of `obj2` into `obj`.
! This includes the initiation flag `isInit`.
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Copy_test_1.F90)
!
! See also: [[QuadratureOpt_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the object that receives the options
    CLASS(QuadratureOpt_), INTENT(IN) :: obj2
    !! the object to copy from
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Display the content of the object
!
! Prints the value of `isInit`.
! If `msg` is present, the routine prints it once, on the first line.
! If the object is not initiated, it prints nothing more.
! Otherwise it prints all options, one per line.
!
! Changes:
!   - 2026-12-16: `msg` can be absent, and the routine prints it once
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Display_test_1.F90)
! - [test 2](|classes|QuadratureOpt/examples/Display_test_2.F90)
!   with and without a message

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(QuadratureOpt_), INTENT(IN) :: obj
    !! the object to display
    CHARACTER(*), INTENT(IN), OPTIONAL :: msg
    !! message printed before the content
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitNo
    !! unit number for writing
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetParam@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-05
! summary: Set the parameters of the quadrature options
!
! Sets the options that are present. Other options keep their values.
!
! Each of `quadratureType`, `order`, `nips`, `alpha`, `beta` and `lambda`
! has a vector form and three scalar forms, for example `order`,
! `order1`, `order2` and `order3`.
! The scalar forms set one direction each.
!
! If `isHomogeneous` is true, the vector forms take the first entry
! and use it for all directions.
! The scalar forms are not allowed then.
!
! Setting `order` makes `isOrder` true and `isNips` false.
! Setting `nips` does the opposite.
! The routine reads `isOrder` and `isNips` last.
! They overwrite these flags.
!
! @note
! The routine reads `isHomogeneous` first.
! Pass it in the same call as the vector arguments.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/SetParam_test_1.F90)
!
! See also: [[QuadratureOpt_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_SetParam( &
    obj, isHomogeneous, nsd, xidim, topoType, isOrder, isNips, &
    quadratureType, quadratureType1, quadratureType2, quadratureType3, &
    order, order1, order2, order3, nips, nips1, nips2, nips3, alpha, &
    alpha1, alpha2, alpha3, beta, beta1, beta2, beta3, lambda, lambda1, &
    lambda2, lambda3, refelemDomain, refelemCoord)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to change
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isHomogeneous
    !! true if all directions share the same options
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nsd
    !! number of spatial dimensions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: xidim
    !! xi dimension of the element
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureType(:)
    !! quadrature type in each direction, at most 3 entries.
    !! If `isHomogeneous` is true, the routine reads the first entry.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureType1
    !! quadrature type in direction 1, for `isHomogeneous` false
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureType2
    !! quadrature type in direction 2, for `isHomogeneous` false
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureType3
    !! quadrature type in direction 3, for `isHomogeneous` false
    INTEGER(I4B), INTENT(IN), OPTIONAL :: order(3), order1, order2, order3
    !! order of accuracy in each direction, or in direction 1, 2 or 3
    INTEGER(I4B), INTENT(IN), OPTIONAL :: nips(3), nips1, nips2, nips3
    !! number of integration points in each direction, or in direction
    !! 1, 2 or 3
    REAL(DFP), INTENT(IN), OPTIONAL :: alpha(3), alpha1, alpha2, alpha3
    !! alpha parameter in each direction, or in direction 1, 2 or 3
    REAL(DFP), INTENT(IN), OPTIONAL :: beta(3), beta1, beta2, beta3
    !! beta parameter in each direction, or in direction 1, 2 or 3
    REAL(DFP), INTENT(IN), OPTIONAL :: lambda(3), lambda1, lambda2, lambda3
    !! lambda parameter in each direction, or in direction 1, 2 or 3
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: topoType
    !! element topology name
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isOrder
    !! construct quadrature points based on order of accuracy
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isNips
    !! construct quadrature points based on number of integration points
    CHARACTER(1), OPTIONAL, INTENT(IN) :: refelemDomain
    !! reference element domain, "U" for unit or "B" for biunit
    REAL(DFP), OPTIONAL, INTENT(IN) :: refelemCoord(:, :)
    !! coordinates of the reference element, one column per vertex.
    !! The routine reads at most 3 rows and 8 columns.
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary:  Initiate by parameters
!
! Resets the object to its default values and marks it as initiated.
! Then it sets the options that are present, as [[QuadratureOpt_:SetParam]]
! does.
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Initiate_test_1.F90)
!
! See also: [[QuadratureOpt_:SetParam]], [[QuadratureOpt_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate( &
    obj, isHomogeneous, quadratureType, order, isOrder, nips, isNips, &
    alpha, beta, lambda, topoType, nsd, xidim, refelemDomain, refelemCoord)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to initiate
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isHomogeneous
    !! true if all directions share the same options
    INTEGER(I4B), INTENT(IN), OPTIONAL :: quadratureType(:)
    !! quadrature type in each direction, at most 3 entries
    INTEGER(I4B), INTENT(IN), OPTIONAL :: order(:)
    !! order of accuracy in each direction, at most 3 entries
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isOrder
    !! construct quadrature points based on order of accuracy
    INTEGER(I4B), INTENT(IN), OPTIONAL :: nips(:)
    !! number of integration points in each direction, at most 3 entries
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isNips
    !! construct quadrature points based on number of integration points
    REAL(DFP), INTENT(IN), OPTIONAL :: alpha(:)
    !! alpha parameter in each direction, at most 3 entries
    REAL(DFP), INTENT(IN), OPTIONAL :: beta(:)
    !! beta parameter in each direction, at most 3 entries
    REAL(DFP), INTENT(IN), OPTIONAL :: lambda(:)
    !! lambda parameter in each direction, at most 3 entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nsd
    !! number of spatial dimensions
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: xidim
    !! xi dimension of the element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: topoType
    !! element topology name
    CHARACTER(1), OPTIONAL, INTENT(IN) :: refelemDomain
    !! reference element domain, "U" for unit or "B" for biunit
    REAL(DFP), OPTIONAL, INTENT(IN) :: refelemCoord(:, :)
    !! coordinates of the reference element, one column per vertex
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                            GetParam@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-19
! summary: Get parameters of quadrature
!
! Returns the options that are present in the argument list.
! Each of `quadratureType`, `order`, `nips`, `alpha`, `beta` and `lambda`
! has a vector form with 3 entries and three scalar forms, for example
! `order`, `order1`, `order2` and `order3`.
!
! The array `refelemCoord` can be smaller than 3 by 8.
! The routine then returns the rows and columns that fit.
! It returns zeros if the caller never set the coordinates.
!
! @note
! The vector arguments must have at least 3 entries.
! The routine writes all 3 directions, whatever `isHomogeneous` is.
! @endnote
!
! Changes:
!   - 2026-12-16: `nips1`, `nips2` and `nips3` are integers
!   - 2026-12-16: Added `xidim`, `refelemDomain` and `refelemCoord`
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/GetParam_test_1.F90)
! - [test 2](|classes|QuadratureOpt/examples/GetParam_test_2.F90)
!   with the number of points and the reference element
!
! See also: [[QuadratureOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_GetParam( &
    obj, isHomogeneous, quadratureType, quadratureType1, quadratureType2, &
    quadratureType3, order, order1, order2, order3, nips, nips1, nips2, &
    nips3, alpha, alpha1, alpha2, alpha3, beta, beta1, beta2, beta3, lambda, &
    lambda1, lambda2, lambda3, nsd, topoType, isOrder, isNips, xidim, &
    refelemDomain, refelemCoord)
    CLASS(QuadratureOpt_), INTENT(IN) :: obj
    !! the object to read
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isHomogeneous
    !! true if all directions share the same options
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: quadratureType(:)
    !! quadrature type in each direction, size at least 3
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: quadratureType1
    !! quadrature type in direction 1
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: quadratureType2
    !! quadrature type in direction 2
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: quadratureType3
    !! quadrature type in direction 3
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: order(:)
    !! order of accuracy in each direction, size at least 3
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: order1
    !! order of accuracy in direction 1
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: order2
    !! order of accuracy in direction 2
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: order3
    !! order of accuracy in direction 3
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: nips(:)
    !! number of integration points in each direction, size at least 3
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nips1
    !! number of integration points in direction 1
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nips2
    !! number of integration points in direction 2
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nips3
    !! number of integration points in direction 3
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: alpha(:)
    !! alpha parameter in each direction, size at least 3
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alpha1
    !! alpha parameter in direction 1
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alpha2
    !! alpha parameter in direction 2
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alpha3
    !! alpha parameter in direction 3
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: beta(:)
    !! beta parameter in each direction, size at least 3
    REAL(DFP), OPTIONAL, INTENT(OUT) :: beta1
    !! beta parameter in direction 1
    REAL(DFP), OPTIONAL, INTENT(OUT) :: beta2
    !! beta parameter in direction 2
    REAL(DFP), OPTIONAL, INTENT(OUT) :: beta3
    !! beta parameter in direction 3
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: lambda(:)
    !! lambda parameter in each direction, size at least 3
    REAL(DFP), OPTIONAL, INTENT(OUT) :: lambda1
    !! lambda parameter in direction 1
    REAL(DFP), OPTIONAL, INTENT(OUT) :: lambda2
    !! lambda parameter in direction 2
    REAL(DFP), OPTIONAL, INTENT(OUT) :: lambda3
    !! lambda parameter in direction 3
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nsd
    !! number of spatial dimensions
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: topoType
    !! element topology name
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isOrder
    !! true if the points follow from the order of accuracy
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isNips
    !! true if the points follow from the number of integration points
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: xidim
    !! xi dimension of the element
    CHARACTER(1), OPTIONAL, INTENT(OUT) :: refelemDomain
    !! reference element domain, "U" for unit or "B" for biunit
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: refelemCoord(:, :)
    !! coordinates of the reference element, one column per vertex.
    !! The routine writes at most 3 rows and 8 columns.
  END SUBROUTINE obj_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                      ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary: Import data from toml table
!
! Resets the object, marks it as initiated, and reads the options from
! the toml table `table`.
! Keys that are missing keep their default values.
!
! The table can have these keys.
!
! - `isHomogeneous`: boolean, default false.
! - `nsd`: integer.
! - `topoType`: element name as a string. The routine maps it to a topology.
! - `quadratureType`: one string, or an array of up to 3 strings.
! - `order`: one integer, or an array of up to 3 integers.
! - `nips`: one integer, or an array of up to 3 integers.
! - `alpha`, `beta`, `lambda`: one real, or an array of up to 3 reals.
!
! A single value applies to all three directions.
! The key `order` sets `isOrder` and the key `nips` sets `isNips`.
! The names in `quadratureType` can be in any case.
! The object stores them in upper case.
! An unknown name is an error in debug builds.
!
! The optional arguments `topoType`, `nsd`, `xidim`, `refelemDomain` and
! `refelemCoord` take effect after the table.
! They overwrite the values read from the table.
!
! Changes:
!   - 2026-12-16: Stores the names of the quadrature types in upper case
!   - 2026-12-23: Debug builds check the names in `quadratureType`
!
! Examples
!
! - [test 2](|classes|QuadratureOpt/examples/ImportFromToml_test_2.F90)
! - [test 3](|classes|QuadratureOpt/examples/ImportFromToml_test_3.F90)
!   with the stored names
! - [test 4](|classes|QuadratureOpt/examples/ImportFromToml_test_4.F90)
!   with unknown names
!
! See also: [[QuadratureOpt_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table, topoType, nsd, xidim, &
                                        refelemDomain, refelemCoord)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to initiate
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the toml table that holds the options
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: topoType
    !! element topology name, overwrites the table value
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nsd
    !! number of spatial dimensions, overwrites the table value
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: xidim
    !! xi dimension of the element
    CHARACTER(1), OPTIONAL, INTENT(IN) :: refelemDomain
    !! reference element domain, "U" for unit or "B" for biunit
    REAL(DFP), OPTIONAL, INTENT(IN) :: refelemCoord(:, :)
    !! coordinates of the reference element, one column per vertex
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                      ImportFromToml@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary:  Import quadrature options from a toml file
!
! Reads a toml file, finds the table named `tomlName`, and imports the
! options from it.
! Give the file either as the open file `afile` or by its name `filename`.
!
! If `printToml` is true, the routine prints the table to the screen.
!
! See [[QuadratureOpt_:ImportFromToml1]] for the keys of the table.
!
! @note
! In release builds a missing table is not reported.
! @endnote
!
! Changes:
!   - 2026-12-16: Uses the value of `printToml`, in debug and release
!     builds
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/ImportFromToml_test_1.F90)
! - [test 3](|classes|QuadratureOpt/examples/ImportFromToml_test_3.F90)
!   with `printToml`
!
! See also: [[QuadratureOpt_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml, topoType, nsd, xidim, &
                                        refelemDomain, refelemCoord)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to initiate
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the table in the toml file
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! the toml file, already open
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the table to the screen; default is `.FALSE.`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: topoType
    !! element topology name, overwrites the table value
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nsd
    !! number of spatial dimensions, overwrites the table value
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: xidim
    !! xi dimension of the element
    CHARACTER(1), OPTIONAL, INTENT(IN) :: refelemDomain
    !! reference element domain, "U" for unit or "B" for biunit
    REAL(DFP), OPTIONAL, INTENT(IN) :: refelemCoord(:, :)
    !! coordinates of the reference element, one column per vertex
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary:  Deallocate the object
!
! Resets every component to its default value.
! The object is then not initiated.
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Deallocate_test_1.F90)
! - [test 2](|classes|QuadratureOpt/examples/Deallocate_test_2.F90)
!   with the constant `DefaultQuadratureOpt`
!
! See also: [[QuadratureOpt_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(QuadratureOpt_), INTENT(inout) :: obj
    !! the object to reset
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                             Line_GetQuadraturePoint@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-15
! summary: Get the quadrature points on a line
!
! Builds the quadrature points of a line element from the options in `obj`.
!
! 1. If `isOrder` is true, the number of points follows from `order(1)`
!    and `quadratureType(1)`.
! 2. Otherwise, the number of points is `nips(1)`.
!
! The line ends are the first two columns of `refelemCoord`.
! If `refelemCoord` was never set, they follow from `refelemDomain`:
! `[0, 1]` for `"U"` and `[-1, 1]` for `"B"`.
! The routine uses `alpha(1)`, `beta(1)` and `lambda(1)` for the
! quadrature types that need them.
!
! @note
! `xidim` must be nonzero.
! `isOrder` and `isNips` must not both be true.
! Debug builds report an error otherwise.
! @endnote
!
! Changes:
!   - 2026-12-16: Uses `refelemDomain` if `refelemCoord` was never set
!   - 2026-12-16: Debug builds report an error if `xidim` is zero
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Line_GetQuadraturePoints_test_1.F90)
! - [test 2](|classes|QuadratureOpt/examples/Line_GetQuadraturePoints_test_2.F90)
!   without `refelemCoord`
!
! See also: [[QuadratureOpt_:Triangle_GetQuadraturePoints]],
! [[QuadratureOpt_:Quadrangle_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Line_GetQuadraturePoints(obj, quad)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the quadrature options
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! the quadrature points.
    !! Each column is one point.
    !! The first `xidim` rows are the coordinates and the last row is the
    !! weight.
  END SUBROUTINE Line_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                     Triangle_GetQuadraturePoint@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-15
! summary: Get the quadrature points on a triangle
!
! Builds the quadrature points of a triangle from the options in `obj`.
!
! 1. If `isOrder` is true, the number of points follows from `order(1)`
!    and `quadratureType(1)`.
! 2. Otherwise, the number of points is `nips(1)`.
!
! The triangle vertices are the first three columns of `refelemCoord`.
! If `refelemCoord` was never set, they are the vertices of the reference
! triangle `refelemDomain`.
!
! @note
! `xidim` must be nonzero.
! `isOrder` and `isNips` must not both be true.
! Debug builds report an error otherwise.
! @endnote
!
! Changes:
!   - 2026-12-16: Uses `refelemDomain` if `refelemCoord` was never set
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Triangle_GetQuadraturePoints_test_1.F90)
! - [test 2](|classes|QuadratureOpt/examples/Triangle_GetQuadraturePoints_test_2.F90)
!   without `refelemCoord`
!
! See also: [[QuadratureOpt_:Line_GetQuadraturePoints]],
! [[QuadratureOpt_:Quadrangle_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Triangle_GetQuadraturePoints(obj, quad)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the quadrature options
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! the quadrature points.
    !! Each column is one point.
    !! The first `xidim` rows are the coordinates and the last row is the
    !! weight.
  END SUBROUTINE Triangle_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                Tetrahedron_GetQuadraturePoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Get the quadrature points on a tetrahedron
!
! Builds the quadrature points of a tetrahedron from the options in `obj`.
!
! 1. If `isOrder` is true, the rule integrates polynomials of degree
!    `order(1)` exactly. Up to degree 21 it is the economical rule from the
!    Solin tables, above it a tensor product rule.
! 2. Otherwise, the number of points is `nips(1)`. It must be the size of
!    one of the Solin rules.
!
! The tetrahedron vertices are the first four columns of `refelemCoord`.
! If `refelemCoord` was never set, they are the vertices of the reference
! tetrahedron `refelemDomain`.
!
! @note
! `xidim` must be 3.
! `isOrder` and `isNips` must not both be true.
! Debug builds report an error otherwise.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Tetrahedron_GetQuadraturePoints_test_1.F90)
! - [test 2](|classes|QuadratureOpt/examples/Tetrahedron_GetQuadraturePoints_test_2.F90)
!   with `nips`
!
! See also: [[QuadratureOpt_:Triangle_GetQuadraturePoints]],
! [[QuadratureOpt_:Tetrahedron_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Tetrahedron_GetQuadraturePoints(obj, quad)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the quadrature options
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! the quadrature points.
    !! Each column is one point.
    !! Rows 1 to 3 are the coordinates and row 4 is the weight.
  END SUBROUTINE Tetrahedron_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                 Hexahedron_GetQuadraturePoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Get the quadrature points on a hexahedron
!
! Builds the quadrature points of a hexahedron from the options in `obj`.
! The rule is a tensor product of three line rules.
!
! 1. If `isOrder` is true, the number of points in each direction follows
!    from `order(1:3)` and `quadratureType(1:3)`.
! 2. Otherwise, the numbers of points are `nips(1:3)`.
!
! The total number of points is the product of the three numbers.
! The hexahedron vertices are the first eight columns of `refelemCoord`.
! If `refelemCoord` was never set, they are the vertices of the reference
! hexahedron `refelemDomain`.
!
! @note
! `xidim` must be 3.
! `isOrder` and `isNips` must not both be true.
! Debug builds report an error otherwise.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Hexahedron_GetQuadraturePoints_test_1.F90)
!
! See also: [[QuadratureOpt_:Quadrangle_GetQuadraturePoints]],
! [[QuadratureOpt_:Hexahedron_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Hexahedron_GetQuadraturePoints(obj, quad)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the quadrature options
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! the quadrature points.
    !! Each column is one point.
    !! Rows 1 to 3 are the coordinates and row 4 is the weight.
  END SUBROUTINE Hexahedron_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                    Quadrangle_GetQuadraturePoint@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-15
! summary: Get the quadrature points on a quadrangle
!
! Builds the quadrature points of a quadrangle from the options in `obj`.
!
! 1. If `isOrder` is true, the number of points in each direction follows
!    from `order(1:2)` and `quadratureType(1:2)`.
! 2. Otherwise, the numbers of points are `nips(1)` and `nips(2)`.
!
! The total number of points is the product of the two numbers.
! The quadrangle vertices are the first four columns of `refelemCoord`.
! If `refelemCoord` was never set, they are the vertices of the reference
! quadrangle `refelemDomain`.
!
! @note
! `xidim` must be nonzero.
! `isOrder` and `isNips` must not both be true.
! Debug builds report an error otherwise.
! @endnote
!
! Changes:
!   - 2026-12-16: Uses `refelemDomain` if `refelemCoord` was never set
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Quadrangle_GetQuadraturePoints_test_1.F90)
! - [test 2](|classes|QuadratureOpt/examples/Quadrangle_GetQuadraturePoints_test_2.F90)
!   without `refelemCoord`
!
! See also: [[QuadratureOpt_:Line_GetQuadraturePoints]],
! [[QuadratureOpt_:Triangle_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Quadrangle_GetQuadraturePoints(obj, quad)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the quadrature options
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! the quadrature points.
    !! Each column is one point.
    !! The first `xidim` rows are the coordinates and the last row is the
    !! weight.
  END SUBROUTINE Quadrangle_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                        Line_GetFacetQuadraturePoint@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-15
! summary: Get the quadrature points on a face of a line element
!
! Returns the quadrature point on one end of a line.
! A face of a line is a vertex, and the rule has one point of weight 1.
! The order, the number of points and the quadrature type have no effect.
!
! Face 1 is the first column of `refelemCoord`.
! Face 2 is the second column.
! If `refelemCoord` was never set, the ends follow from `refelemDomain`.
!
! @note
! `xidim` must be nonzero, and `localFaceNumber` must be 1 or 2.
! Debug builds report an error otherwise.
! @endnote
!
! Changes:
!   - 2026-12-16: First implementation
!   - 2026-12-16: Uses `refelemDomain` if `refelemCoord` was never set
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Line_GetFacetQuadraturePoints_test_1.F90)
!
! See also: [[QuadratureOpt_:Triangle_GetFacetQuadraturePoints]],
! [[QuadratureOpt_:Quadrangle_GetFacetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Line_GetFacetQuadraturePoints( &
    obj, quad, facetQuad, localFaceNumber)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the quadrature options
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad, facetQuad
    !! `quad` holds the end point in the cell coordinates.
    !! Its first `xidim` rows are the coordinates and its last row is the
    !! weight 1.
    !! `facetQuad` holds one point with the coordinate 0 and the weight 1.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number of the line, 1 or 2
  END SUBROUTINE Line_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                    Triangle_GetFacetQuadraturePoint@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-15
! summary: Get the quadrature points on a face of a triangle
!
! Builds the quadrature points on one edge of a triangle.
! It gives them twice: in the face coordinates and in the cell
! coordinates.
!
! 1. If `isOrder` is true, the number of points follows from `order(1)`
!    and `quadratureType(1)`.
! 2. Otherwise, the number of points is `nips(1)`.
! 3. The routine builds the points on the line `[-1, 1]` in `facetQuad`.
! 4. It maps them onto the edge `localFaceNumber` of the triangle.
!    The result is in `quad`.
!
! The triangle vertices are the first three columns of `refelemCoord`.
! If `refelemCoord` was never set, they follow from `refelemDomain`.
!
! @note
! `xidim` must be nonzero.
! `isOrder` and `isNips` must not both be true.
! Debug builds report an error otherwise.
! @endnote
!
! Changes:
!   - 2026-12-16: Uses `refelemDomain` if `refelemCoord` was never set
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Triangle_GetFacetQuadraturePoints_test_1.F90)
!
! See also: [[QuadratureOpt_:Quadrangle_GetFacetQuadraturePoints]],
! [[QuadratureOpt_:Triangle_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Triangle_GetFacetQuadraturePoints( &
    obj, quad, facetQuad, localFaceNumber)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the quadrature options
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad, facetQuad
    !! `quad` holds the points on the edge in the cell coordinates.
    !! Its first `xidim` rows are the coordinates and its last row is the
    !! weight.
    !! `facetQuad` holds the points on the line `[-1, 1]`.
    !! Its first row is the coordinate and its second row is the weight.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local edge number of the triangle, from 1 to 3
  END SUBROUTINE Triangle_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                              Tetrahedron_GetFacetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Get the quadrature points on a face of a tetrahedron
!
! Builds the quadrature points on one triangular face of a tetrahedron.
! It gives them twice: in the face coordinates and in the cell
! coordinates.
!
! 1. If `isOrder` is true, the rule on the face integrates polynomials of
!    degree `order(1)` exactly.
! 2. Otherwise, the number of points is `nips(1)`. It must be the size of
!    one of the triangle rules.
! 3. The routine builds the points on the reference triangle
!    `refelemDomain` in `facetQuad`.
! 4. It maps them onto the face `localFaceNumber` of the tetrahedron.
!    The result is in `quad`.
!
! The vertices of face `localFaceNumber` are the columns of
! `FacetConnectivity_Tetrahedron` for the Lagrange basis:
! `[1, 3, 2]`, `[1, 2, 4]`, `[1, 4, 3]` and `[2, 3, 4]`. The mesh numbers
! the faces in the same way. Vertex `k` of the face is the image of
! vertex `k` of the reference triangle.
!
! The weights in `quad` are the weights of the reference triangle, as in
! `facetQuad`. They are not scaled by the area of the face.
!
! The tetrahedron vertices are the first four columns of `refelemCoord`.
! If `refelemCoord` was never set, they follow from `refelemDomain`.
!
! @note
! `xidim` must be 3.
! `isOrder` and `isNips` must not both be true.
! Debug builds report an error otherwise.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Tetrahedron_GetFacetQuadraturePoints_test_1.F90)
!
! See also: [[QuadratureOpt_:Triangle_GetFacetQuadraturePoints]],
! [[QuadratureOpt_:Tetrahedron_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Tetrahedron_GetFacetQuadraturePoints( &
    obj, quad, facetQuad, localFaceNumber)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the quadrature options
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad, facetQuad
    !! `quad` holds the points on the face in the cell coordinates.
    !! Rows 1 to 3 are the coordinates and row 4 is the weight.
    !! `facetQuad` holds the same points on the reference triangle.
    !! Rows 1 and 2 are the coordinates and row 3 is the weight.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number of the tetrahedron, from 1 to 4
  END SUBROUTINE Tetrahedron_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                               Hexahedron_GetFacetQuadraturePoints@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Get the quadrature points on a face of a hexahedron
!
! Builds the quadrature points on one quadrilateral face of a hexahedron.
! It gives them twice: in the face coordinates and in the cell
! coordinates.
!
! 1. The routine builds a tensor product rule on the reference
!    quadrangle `refelemDomain` in `facetQuad`.
! 2. It maps the points onto the face `localFaceNumber` of the
!    hexahedron with the bilinear map. The result is in `quad`.
!
! The vertices of face `localFaceNumber` are the columns of
! `FacetConnectivity_Hexahedron` for the Lagrange basis:
! `[1, 4, 3, 2]`, `[5, 6, 7, 8]`, `[1, 5, 8, 4]`, `[2, 3, 7, 6]`,
! `[1, 2, 6, 5]` and `[3, 4, 8, 7]`. The mesh numbers the faces in the
! same way. Vertex `k` of the face is the image of vertex `k` of the
! reference quadrangle.
!
! Each face direction follows one cell direction. Face direction 1 runs
! from face vertex 1 to 2, face direction 2 from face vertex 1 to 4.
! The order, the number of points, the quadrature type and the Jacobi
! parameters of a face direction are those of its cell direction.
! For example, face 1 uses the y direction, then the x direction.
!
! The weights in `quad` are the weights of the reference quadrangle, as
! in `facetQuad`. They are not scaled by the area of the face.
!
! The hexahedron vertices are the first eight columns of `refelemCoord`.
! If `refelemCoord` was never set, they follow from `refelemDomain`.
!
! @note
! `xidim` must be 3 and `localFaceNumber` must be from 1 to 6.
! `isOrder` and `isNips` must not both be true.
! Debug builds report an error otherwise.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Hexahedron_GetFacetQuadraturePoints_test_1.F90)
!
! See also: [[QuadratureOpt_:Quadrangle_GetQuadraturePoints]],
! [[QuadratureOpt_:Hexahedron_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Hexahedron_GetFacetQuadraturePoints( &
    obj, quad, facetQuad, localFaceNumber)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the quadrature options
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad, facetQuad
    !! `quad` holds the points on the face in the cell coordinates.
    !! Rows 1 to 3 are the coordinates and row 4 is the weight.
    !! `facetQuad` holds the same points on the reference quadrangle.
    !! Rows 1 and 2 are the coordinates and row 3 is the weight.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number of the hexahedron, from 1 to 6
  END SUBROUTINE Hexahedron_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                    Quadrangle_GetFacetQuadraturePoint@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-15
! summary: Get the quadrature points on a face of a quadrangle
!
! Builds the quadrature points on one edge of a quadrangle.
! It gives them twice: in the face coordinates and in the cell
! coordinates.
!
! 1. If `isOrder` is true, the number of points follows from `order(1)`
!    and `quadratureType(1)`.
! 2. Otherwise, the number of points is `nips(1)`.
! 3. The routine builds the points on the line `[-1, 1]` in `facetQuad`.
! 4. It maps them onto the edge `localFaceNumber` of the quadrangle.
!    The result is in `quad`.
!
! The quadrangle vertices are the first four columns of `refelemCoord`.
! If `refelemCoord` was never set, they follow from `refelemDomain`.
!
! @note
! `xidim` must be nonzero.
! `isOrder` and `isNips` must not both be true.
! Debug builds report an error otherwise.
! @endnote
!
! Changes:
!   - 2026-12-16: Uses `refelemDomain` if `refelemCoord` was never set
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Quadrangle_GetFacetQuadraturePoints_test_1.F90)
!
! See also: [[QuadratureOpt_:Triangle_GetFacetQuadraturePoints]],
! [[QuadratureOpt_:Quadrangle_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Quadrangle_GetFacetQuadraturePoints( &
    obj, quad, facetQuad, localFaceNumber)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the quadrature options
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad, facetQuad
    !! `quad` holds the points on the edge in the cell coordinates.
    !! Its first `xidim` rows are the coordinates and its last row is the
    !! weight.
    !! `facetQuad` holds the points on the line `[-1, 1]`.
    !! Its first row is the coordinate and its second row is the weight.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local edge number of the quadrangle, from 1 to 4
  END SUBROUTINE Quadrangle_GetFacetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetTotalQuadraturePoint@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-15
! summary: Get the total number of quadrature points
!
! Returns the number of quadrature points for the current options.
!
! If `isNips` is true, the result comes from `nips`.
! For a quadrangle it is the product of the entries for the two
! directions.
! For a hexahedron it is the product for the three directions.
! For other topologies it is the first entry.
! If `isHomogeneous` is true, the first entry serves every direction.
!
! If `isOrder` is true, the result comes from the orders and the
! quadrature types, for the topology `topoType`.
!
! @note
! Either `isOrder` or `isNips` must be true, but not both.
! If none is true, the result is not defined.
! Debug builds report an error in both cases.
! @endnote
!
! Changes:
!   - 2026-12-16: Debug builds report an error if both flags are true
!   - 2026-12-16: `obj` is `INTENT(IN)`
!
! Returns:
!   ans : INTEGER(I4B) - total number of quadrature points
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/GetTotalQuadraturePoints_test_1.F90)
! - [test 2](|classes|QuadratureOpt/examples/GetTotalQuadraturePoints_test_2.F90)
!   with both flags true, and with an `INTENT(IN)` object

INTERFACE
  MODULE FUNCTION obj_GetTotalQuadraturePoints(obj) RESULT(ans)
    CLASS(QuadratureOpt_), INTENT(IN) :: obj
    !! the quadrature options
    INTEGER(I4B) :: ans
    !! total number of quadrature points
  END FUNCTION obj_GetTotalQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetRefElemCoord@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the reference element coordinates
!
! Stores the coordinates of the reference element.
! Each column is one vertex.
! It keeps at most 3 rows and 8 columns.
! It drops extra rows and columns.
! Other entries keep their values.
! If `refelemCoord` is absent, nothing changes.
!
! These coordinates take priority over `refelemDomain`.
! A later change of `refelemDomain` does not move them.
! To return to `refelemDomain`, call `Initiate` or `Deallocate`.
!
! Changes:
!   - 2026-12-16: `refelemDomain` gives the vertices until the first call
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/SetRefElemCoord_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetRefElemCoord(obj, refelemCoord)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to change
    REAL(DFP), OPTIONAL, INTENT(IN) :: refelemCoord(:, :)
    !! coordinates of the reference element, one column per vertex
  END SUBROUTINE obj_SetRefElemCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetOrder@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the order of accuracy
!
! Sets the order of accuracy in each direction.
! It makes `isOrder` true and `isNips` false.
!
! 1. If `order` is present and `isHomogeneous` is true, every direction
!    gets `order(1)`.
! 2. If `order` is present and `isHomogeneous` is false, the routine
!    copies the first three entries of `order`.
! 3. Otherwise, each of `order1`, `order2` and `order3` sets its own
!    direction.
!
! If no argument is present, nothing changes.
!
! @note
! If `isHomogeneous` is true, pass `order` and not `order1`, `order2`
! or `order3`.
! Debug builds report an error otherwise.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/SetOrder_test_1.F90)
!
! See also: [[QuadratureOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder(obj, order, order1, order2, order3)
    CLASS(QuadratureOpt_), INTENT(inout) :: obj
    !! the object to change
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! order of accuracy in each direction, at most 3 entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order1
    !! order of accuracy in direction 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order2
    !! order of accuracy in direction 2
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order3
    !! order of accuracy in direction 3
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                    Line_SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the order of accuracy on a line
!
! Sets the order of accuracy to `order` in every direction.
! It makes `isHomogeneous` and `isOrder` true and `isNips` false.
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Line_SetOrder_test_1.F90)
!
! See also: [[QuadratureOpt_:SetOrder]]

INTERFACE
  MODULE SUBROUTINE Line_SetOrder(obj, order)
    CLASS(QuadratureOpt_), INTENT(inout) :: obj
    !! the object to change
    INTEGER(I4B), INTENT(IN) :: order
    !! order of accuracy
  END SUBROUTINE Line_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                Triangle_SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the order of accuracy on a triangle
!
! Sets the order of accuracy to `order` in every direction.
! It makes `isHomogeneous` and `isOrder` true and `isNips` false.
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Triangle_SetOrder_test_1.F90)
!
! See also: [[QuadratureOpt_:SetOrder]]

INTERFACE
  MODULE SUBROUTINE Triangle_SetOrder(obj, order)
    CLASS(QuadratureOpt_), INTENT(inout) :: obj
    !! the object to change
    INTEGER(I4B), INTENT(IN) :: order
    !! order of accuracy
  END SUBROUTINE Triangle_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                            Tetrahedron_SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Set the order of accuracy on a tetrahedron
!
! Sets the order of accuracy to `order` in every direction.
! It makes `isHomogeneous` and `isOrder` true and `isNips` false.
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Tetrahedron_SetOrder_test_1.F90)
!
! See also: [[QuadratureOpt_:SetOrder]]

INTERFACE
  MODULE SUBROUTINE Tetrahedron_SetOrder(obj, order)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to change
    INTEGER(I4B), INTENT(IN) :: order
    !! order of accuracy
  END SUBROUTINE Tetrahedron_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                             Hexahedron_SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Set the order of accuracy on a hexahedron
!
! Sets the order of accuracy in the three directions.
! It makes `isOrder` true and `isNips` false.
!
! 1. If `order` has one entry, every direction gets it.
! 2. If `order` has two or more entries, the directions get its first
!    three entries.
! 3. If two or three of `order1`, `order2` and `order3` are present,
!    each sets its own direction.
! 4. If one of them is present and `isHomogeneous` is true, every
!    direction gets it.
! 5. If one of them is present and `isHomogeneous` is false, its own
!    direction changes and the others keep their values.
!
! If `isHomogeneous` is true at the end but the three directions have
! different quadrature types, it becomes false.
!
! If no argument is present, nothing changes.
! An empty `order` counts as absent.
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Hexahedron_SetOrder_test_1.F90)
!
! See also: [[QuadratureOpt_:Quadrangle_SetOrder]]

INTERFACE
  MODULE SUBROUTINE Hexahedron_SetOrder(obj, order, order1, order2, order3)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to change
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! order of accuracy, one entry or one per direction
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order1
    !! order of accuracy in direction 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order2
    !! order of accuracy in direction 2
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order3
    !! order of accuracy in direction 3
  END SUBROUTINE Hexahedron_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                              Quadrangle_SetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the order of accuracy on a quadrangle
!
! Sets the order of accuracy in the two directions.
! It makes `isOrder` true and `isNips` false.
!
! 1. If `order` has one entry, both directions get it.
!    `isHomogeneous` becomes true.
! 2. If `order` has two or more entries, the directions get `order(1)`
!    and `order(2)`.
!    `isHomogeneous` becomes false.
! 3. If `order1` and `order2` are both present, the directions get them.
!    `isHomogeneous` becomes false.
! 4. If one of `order1` and `order2` is present and `isHomogeneous`
!    is true, both directions get it.
! 5. If one of them is present and `isHomogeneous` is false, its own
!    direction changes and the other keeps its value.
!
! If `isHomogeneous` is true at the end but the two directions have
! different quadrature types, it becomes false.
!
! If no argument is present, nothing changes.
! An empty `order` counts as absent.
!
! Changes:
!   - 2026-12-16: A call without arguments changes nothing
!   - 2026-12-18: `isHomogeneous` is false if the types differ
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Quadrangle_SetOrder_test_1.F90)
! - [test 2](|classes|QuadratureOpt/examples/Quadrangle_SetOrder_test_2.F90)
!   without arguments
! - [test 3](|classes|QuadratureOpt/examples/Quadrangle_SetOrder_test_3.F90)
!   one order with different types
!
! See also: [[QuadratureOpt_:SetOrder]]

INTERFACE
  MODULE SUBROUTINE Quadrangle_SetOrder(obj, order, order1, order2)
    CLASS(QuadratureOpt_), INTENT(inout) :: obj
    !! the object to change
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order(:)
    !! order of accuracy, one entry or one per direction
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order1
    !! order of accuracy in direction 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order2
    !! order of accuracy in direction 2
  END SUBROUTINE Quadrangle_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetQuadratureType@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary:  Set the quadrature type
!
! Sets the quadrature type in each direction.
! It also stores the matching upper-case name of the type.
!
! 1. If `quadratureType` is present and `isHomogeneous` is true, every
!    direction gets `quadratureType(1)`.
! 2. If `quadratureType` is present and `isHomogeneous` is false, the
!    routine copies the first three entries of `quadratureType`.
! 3. Otherwise, each of `quadratureType1`, `quadratureType2` and
!    `quadratureType3` sets its own direction.
!
! If no argument is present, nothing changes.
!
! @note
! If `isHomogeneous` is true, pass `quadratureType` and not
! `quadratureType1`, `quadratureType2` or `quadratureType3`.
! Debug builds report an error otherwise.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/SetQuadratureType_test_1.F90)
!
! See also: [[QuadratureOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2, quadratureType3)
    CLASS(QuadratureOpt_), INTENT(inout) :: obj
    !! the object to change
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! quadrature type in each direction, at most 3 entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! quadrature type in direction 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! quadrature type in direction 2
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType3
    !! quadrature type in direction 3
  END SUBROUTINE obj_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                           Line_SetQuadratureType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set type of quadrature on line
!
! Sets the quadrature type to `quadratureType` in every direction.
! It also stores the matching upper-case name of the type.
! It makes `isHomogeneous` true.
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Line_SetQuadratureType_test_1.F90)
!
! See also: [[QuadratureOpt_:SetQuadratureType]]

INTERFACE
  MODULE SUBROUTINE Line_SetQuadratureType(obj, quadratureType)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to change
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! quadrature type
  END SUBROUTINE Line_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                       Triangle_SetQuadratureType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set type of quadrature on triangle
!
! Sets the quadrature type to `quadratureType` in every direction.
! It also stores the matching upper-case name of the type.
! It makes `isHomogeneous` true.
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Triangle_SetQuadratureType_test_1.F90)
!
! See also: [[QuadratureOpt_:SetQuadratureType]]

INTERFACE
  MODULE SUBROUTINE Triangle_SetQuadratureType(obj, quadratureType)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to change
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! quadrature type
  END SUBROUTINE Triangle_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                    Tetrahedron_SetQuadratureType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Set type of quadrature on tetrahedron
!
! Sets the quadrature type to `quadratureType` in every direction.
! It also stores the matching upper-case name of the type.
! It makes `isHomogeneous` true.
!
! @note
! The tetrahedron rules of easifemBase do not use the quadrature type.
! The type is stored for the other routines of `obj`.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Tetrahedron_SetQuadratureType_test_1.F90)
!
! See also: [[QuadratureOpt_:SetQuadratureType]]

INTERFACE
  MODULE SUBROUTINE Tetrahedron_SetQuadratureType(obj, quadratureType)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to change
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! quadrature type
  END SUBROUTINE Tetrahedron_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                     Hexahedron_SetQuadratureType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Set type of quadrature on hexahedron
!
! Sets the quadrature type in the three directions of a hexahedron.
! It also stores the matching upper-case name of the type.
!
! 1. If `quadratureType` has one entry, every direction gets it.
! 2. If `quadratureType` has more entries, the directions get its first
!    three entries.
! 3. If two or three of `quadratureType1`, `quadratureType2` and
!    `quadratureType3` are present, each sets its own direction.
! 4. If one of them is present and `isHomogeneous` is true, every
!    direction gets that value.
! 5. If one of them is present and `isHomogeneous` is false, its own
!    direction changes. The other directions keep their values.
!
! If `isHomogeneous` is true at the end but the three directions have
! different orders (in order mode) or numbers of points (in nips mode),
! it becomes false.
!
! If no argument is present, nothing changes.
! An empty `quadratureType` counts as absent.
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Hexahedron_SetQuadratureType_test_1.F90)
!
! See also: [[QuadratureOpt_:Quadrangle_SetQuadratureType]]

INTERFACE
  MODULE SUBROUTINE Hexahedron_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2, quadratureType3)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to change
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! quadrature type, one entry or one per direction
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! quadrature type in direction 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! quadrature type in direction 2
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType3
    !! quadrature type in direction 3
  END SUBROUTINE Hexahedron_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                     Quadrangle_SetQuadratureType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set type of quadrature on Quadrangle
!
! Sets the quadrature type in the two directions of a quadrangle.
! It also stores the matching upper-case name of the type.
!
! 1. If `quadratureType` has one entry, every direction gets it.
!    `isHomogeneous` becomes true.
! 2. If `quadratureType` has more entries, directions 1 and 2 get the
!    first two. `isHomogeneous` becomes false.
! 3. If `quadratureType1` and `quadratureType2` are both present,
!    they set directions 1 and 2. `isHomogeneous` becomes false.
! 4. If one of them is present and `isHomogeneous` is true, every
!    direction gets that value.
! 5. If one of them is present and `isHomogeneous` is false, its own
!    direction changes. The other directions keep their values.
!
! If `isHomogeneous` is true at the end but the two directions have
! different orders (in order mode) or numbers of points (in nips mode),
! it becomes false.
!
! If no argument is present, nothing changes.
! An empty `quadratureType` counts as absent.
!
! Changes:
!   - 2026-12-16: A call without arguments changes nothing
!   - 2026-12-16: Updates the stored upper-case name of the type
!   - 2026-12-18: `isHomogeneous` is false if the orders differ
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/Quadrangle_SetQuadratureType_test_1.F90)
! - [test 2](|classes|QuadratureOpt/examples/Quadrangle_SetQuadratureType_test_2.F90)
!   without arguments, and the stored name
! - [test 3](|classes|QuadratureOpt/examples/Quadrangle_SetQuadratureType_test_3.F90)
!   one type with different orders
!
! See also: [[QuadratureOpt_:SetQuadratureType]]

INTERFACE
  MODULE SUBROUTINE Quadrangle_SetQuadratureType( &
    obj, quadratureType, quadratureType1, quadratureType2)
    CLASS(QuadratureOpt_), INTENT(INOUT) :: obj
    !! the object to change
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType(:)
    !! quadrature type in each direction, one or two entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType1
    !! quadrature type in direction 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType2
    !! quadrature type in direction 2
  END SUBROUTINE Quadrangle_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                                             SetNips@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the number of integration points
!
! Sets the number of integration points in each direction.
! It makes `isNips` true and `isOrder` false.
!
! 1. If `nips` is present and `isHomogeneous` is true, every direction
!    gets `nips(1)`.
! 2. If `nips` is present and `isHomogeneous` is false, the routine
!    copies the first three entries of `nips`.
! 3. Otherwise, each of `nips1`, `nips2` and `nips3` sets its own
!    direction.
!
! If no argument is present, nothing changes.
!
! @note
! If `isHomogeneous` is true, pass `nips` and not `nips1`, `nips2`
! or `nips3`.
! Debug builds report an error otherwise.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/SetNips_test_1.F90)
!
! See also: [[QuadratureOpt_:SetOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetNips(obj, nips, nips1, nips2, nips3)
    CLASS(QuadratureOpt_), INTENT(inout) :: obj
    !! the object to change
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nips(:)
    !! number of points in each direction, at most 3 entries
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nips1
    !! number of points in direction 1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nips2
    !! number of points in direction 2
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nips3
    !! number of points in direction 3
  END SUBROUTINE obj_SetNips
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetAlpha@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the alpha parameter
!
! Sets the `alpha` parameter of the Jacobi polynomials in each
! direction.
!
! 1. If `alpha` is present and `isHomogeneous` is true, every direction
!    gets `alpha(1)`.
! 2. If `alpha` is present and `isHomogeneous` is false, the routine
!    copies the first three entries of `alpha`.
! 3. Otherwise, each of `alpha1`, `alpha2` and `alpha3` sets its own
!    direction.
!
! If no argument is present, nothing changes.
!
! @note
! If `isHomogeneous` is true, pass `alpha` and not `alpha1`, `alpha2`
! or `alpha3`.
! Debug builds report an error otherwise.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/SetAlpha_test_1.F90)
!
! See also: [[QuadratureOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetAlpha(obj, alpha, alpha1, alpha2, alpha3)
    CLASS(QuadratureOpt_), INTENT(inout) :: obj
    !! the object to change
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha(:)
    !! alpha in each direction, at most 3 entries
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1
    !! alpha in direction 1
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2
    !! alpha in direction 2
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3
    !! alpha in direction 3
  END SUBROUTINE obj_SetAlpha
END INTERFACE

!----------------------------------------------------------------------------
!                                                             SetBeta@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the beta parameter
!
! Sets the `beta` parameter of the Jacobi polynomials in each
! direction.
!
! 1. If `beta` is present and `isHomogeneous` is true, every direction
!    gets `beta(1)`.
! 2. If `beta` is present and `isHomogeneous` is false, the routine
!    copies the first three entries of `beta`.
! 3. Otherwise, each of `beta1`, `beta2` and `beta3` sets its own
!    direction.
!
! If no argument is present, nothing changes.
!
! @note
! If `isHomogeneous` is true, pass `beta` and not `beta1`, `beta2`
! or `beta3`.
! Debug builds report an error otherwise.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/SetBeta_test_1.F90)
!
! See also: [[QuadratureOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetBeta(obj, beta, beta1, beta2, beta3)
    CLASS(QuadratureOpt_), INTENT(inout) :: obj
    !! the object to change
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta(:)
    !! beta in each direction, at most 3 entries
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta1
    !! beta in direction 1
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta2
    !! beta in direction 2
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta3
    !! beta in direction 3
  END SUBROUTINE obj_SetBeta
END INTERFACE

!----------------------------------------------------------------------------
!                                                           SetLambda@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-17
! summary: Set the lambda parameter
!
! Sets the `lambda` parameter of the ultraspherical polynomials in
! each direction.
!
! 1. If `lambda` is present and `isHomogeneous` is true, every
!    direction gets `lambda(1)`.
! 2. If `lambda` is present and `isHomogeneous` is false, the routine
!    copies the first three entries of `lambda`.
! 3. Otherwise, each of `lambda1`, `lambda2` and `lambda3` sets its
!    own direction.
!
! If no argument is present, nothing changes.
!
! @note
! If `isHomogeneous` is true, pass `lambda` and not `lambda1`,
! `lambda2` or `lambda3`.
! Debug builds report an error otherwise.
! @endnote
!
! Examples
!
! - [test 1](|classes|QuadratureOpt/examples/SetLambda_test_1.F90)
!
! See also: [[QuadratureOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetLambda(obj, lambda, lambda1, lambda2, lambda3)
    CLASS(QuadratureOpt_), INTENT(inout) :: obj
    !! the object to change
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda(:)
    !! lambda in each direction, at most 3 entries
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda1
    !! lambda in direction 1
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda2
    !! lambda in direction 2
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda3
    !! lambda in direction 3
  END SUBROUTINE obj_SetLambda
END INTERFACE

END MODULE QuadratureOpt_Class
