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

MODULE OneDimBasisOpt_Class
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: polyopt => TypePolynomialOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE TxtFile_Class, ONLY: TxtFile_
USE tomlf, ONLY: toml_table
IMPLICIT NONE
PRIVATE

PUBLIC :: OneDimBasisOpt_, TypeOneDimBasisOpt

!----------------------------------------------------------------------------
!                                                             BasisOpt_Class
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-11
! summary: Options that define the basis functions on a line element
!
! `OneDimBasisOpt_` holds the data needed to build basis functions in
! one dimension.
! It stores the polynomial order, the family of the basis, the
! continuity, the interpolation points and the quadrature options.
!
! Create an object with `Initiate`, or read it from a toml file with
! `ImportFromToml`.
! All components are private.
! Use the type-bound procedures to read or change them.
!
! `TypeOneDimBasisOpt` is a constant object that holds the default value
! of every component.
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/Initiate_test_1.F90)
! - [test 2](|classes|OneDimBasisOpt/examples/Initiate_test_2.F90)
!
! See also: [[TypeOneDimBasisOpt]]

TYPE :: OneDimBasisOpt_
  PRIVATE
  LOGICAL(LGT) :: isInit = .FALSE.
  !! `.TRUE.` after `Initiate` runs

  LOGICAL(LGT) :: firstCall = .TRUE.
  !! `.TRUE.` until the first build of the Lagrange shape functions.
  !! If `.FALSE.`, the next build reuses `coeff`.

  LOGICAL(LGT) :: isSpectral = .FALSE.
  !! If `.TRUE.`, the quadrature points equal the interpolation points.
  !! Use `baseInterpolation = "LAGR"` in this case.

  INTEGER(I4B) :: tdof = 0
  !! total number of degrees of freedom
  !! equal to `order + 1` in one dimension

  INTEGER(I4B) :: order = 0
  !! order of the basis functions

  INTEGER(I4B) :: fetype = 0
  !! type of finite element
  !!  Scalar, Vector, Matrix

  INTEGER(I4B) :: dofType = 0
  !! degree of freedom type

  INTEGER(I4B) :: transformType = 0
  !! transformation type

  INTEGER(I4B) :: ipType = ipopt%equidistance
  !! interpolation point type
  !! Used when `baseInterpolation` is Lagrange

  INTEGER(I4B) :: basisType = polyopt%monomial
  !! basis type
  !! Used when `baseInterpolation` is Lagrange
  !! Monomial, Jacobi, Legendre, Chebyshev, Lobatto
  !! Ultraspherical

  INTEGER(I4B) :: cellOrient = 1_I4B
  !! cell orientation

  REAL(DFP) :: alpha = 0.0_DFP
  !! Jacobi polynomial parameter, x, y, z
  REAL(DFP) :: beta = 0.0_DFP
  !! Jacobi polynomial parametera, x, y, z
  REAL(DFP) :: lambda = 0.5_DFP
  !! Ultraspherical polynomial parameter, x, y, z

  CHARACTER(1) :: refelemDomain = "B"
  !! String name for reference element domain.
  !! It can take following values:
  !! - UNIT "U"
  !! - BIUNIT "B"

  CHARACTER(2) :: baseContinuity = "H1"
  !! continuity or conformity of the basis on the reference element
  !! Allowed values: H1, HCurl, HDiv, DG

  CHARACTER(4) :: baseInterpolation = "LAGR"
  !! Type of basis functions used for interpolation on the
  !! reference element
  !! Allowed values:
  !! LagrangeInterpolation
  !! HierarchyInterpolation
  !! OrthogonalInterpolation
  !! HermitInterpolation
  !! SerendipityInterpolation

  REAL(DFP) :: refelemCoord(1, 2) = RESHAPE([-1.0_DFP, 1.0_DFP], [1, 2])
  !! coordinate of reference element

  CHARACTER(128) :: basisType_char = "MONOMIAL"
  !! basis type in string format

  CHARACTER(128) :: ipType_char = "EQUIDISTANCE"
  !! interpolation type in string format

  CHARACTER(128) :: feType_char = "SCALAR"
  !! finite element type in string format

  TYPE(OneDimQuadratureOpt_) :: quadOpt
  !! Quadrature options

  REAL(DFP), ALLOCATABLE :: coeff(:, :), xx(:, :)
  !! `coeff` is the coefficient matrix of the Lagrange polynomials.
  !! It saves computing time.
  !! `xx` holds the basis evaluated at the interpolation points.

  REAL(DFP), ALLOCATABLE :: xij(:, :)
  !! Interpolation points for Lagrange interpolation
  !! Internal work array of the `GetLocalElemShapeData` routines

  REAL(DFP), ALLOCATABLE :: temp(:, :, :)
  !! Temporary array of the `GetLocalElemShapeData` routines
  !! Internal work array

CONTAINS

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate by arguments

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: DEALLOCATE => &
    obj_Deallocate
  !! Deallocate the object

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Copy => obj_Copy
  !! Copy

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the contents of the object

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Set the parameters of the object

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Set the order of the basis functions

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetQuadratureOrder => &
    obj_SetQuadratureOrder
  !! Set the order for quadrature points

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetQuadratureType => &
    obj_SetQuadratureType
  !! Set the quadrature type

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetParam => obj_GetParam
  !! Get the parameters

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetBaseContinuity => &
    obj_GetBaseContinuity
  !! Get the `baseContinuity` value

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetBaseInterpolation => &
    obj_GetBaseInterpolation
  !! Get the `baseInterpolation` value

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetQuadraturePoints => &
    obj_GetQuadraturePoints
  !! Get the quadrature points
  !
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetQuadratureOrder => &
    obj_GetQuadratureOrder
  !! Get the quadrature Order

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetInterpolationPoints => obj_GetInterpolationPoints
  !! Get the interpolation points

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetInterpolationPoint => obj_GetInterpolationPoint
  !! Get an interpolation points

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetTotalQuadraturePoints => obj_GetTotalQuadraturePoints
  !! Get total number of quadrature points

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetCaseName => &
    obj_GetCaseName
  !! Get the case name

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetOrder => obj_GetOrder
  !! Get the order

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetTotalDOF => &
    Obj_GetTotalDOF
  !! Get total degrees of freedom

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    Lagrange_GetLocalElemShapeData
  !! Get local element shape data

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    Hierarchical_GetLocalElemShapeData
  !! Get local element shape data

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    Orthogonal_GetLocalElemShapeData
  !! Get local element shape data

  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetRefElemCoord => obj_GetRefElemCoord
  !! Get the reference element coordinates

  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: ImportFromToml1 => &
    obj_ImportFromToml1
  !! Import from toml table
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: ImportFromToml2 => &
    obj_ImportFromToml2
  !! Import from toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2

END TYPE OneDimBasisOpt_

!----------------------------------------------------------------------------
!                                                        TypeOneDimBasisOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Constant that holds the default values of `OneDimBasisOpt_`
!
! Every component has its default value.
! The toml import uses these values for keys that are missing.
! Read a default with, for example, `TypeOneDimBasisOpt%order`.
!
! See also: [[OneDimBasisOpt_]]

TYPE(OneDimBasisOpt_), PARAMETER :: TypeOneDimBasisOpt = OneDimBasisOpt_()

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-17
! summary:  Initiate OneDimBasisOpt by arguments
!
! Sets up the basis options from the arguments.
!
! 1. It resets `obj` and marks it as initialized.
! 2. It stores the basis parameters.
! 3. It sets `tdof` to `order + 1`.
! 4. It picks the reference element domain and its coordinates.
!    The choice depends on `baseContinuity` and `baseInterpolation`.
! 5. It sets up the quadrature options.
!
! If `isSpectral` is true and `baseInterpolation` is `"LAGR"`, the
! quadrature points are the interpolation points.
! The rule then has `tdof` points.
! The routine ignores the other `quadrature*` arguments.
! It still reads `quadratureAlpha`, `quadratureBeta` and
! `quadratureLambda`.
!
! @note
! Give a Gauss type in `ipType` when `isSpectral` is true.
! The default `Equidistance` has no quadrature rule.
! [[obj_GetQuadraturePoints]] then stops the program.
! @endnote
!
! Changes:
!   - 2026-12-16: If `isSpectral` is true and `ipType` is absent, the
!     quadrature type is the default `ipType`
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/Initiate_test_1.F90)
! - [test 2](|classes|OneDimBasisOpt/examples/Initiate_test_2.F90)
! - [test 3](|classes|OneDimBasisOpt/examples/Initiate_test_3.F90)
!   with a second call on the same object
! - [test 4](|classes|OneDimBasisOpt/examples/Initiate_test_4.F90)
!   with `isSpectral` and no `ipType`
!
! See also: [[obj_Deallocate]], [[obj_SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate( &
    obj, baseContinuity, baseInterpolation, feType, ipType, &
    basisType, alpha, beta, lambda, dofType, transformType, order, &
    quadratureType, quadratureOrder, quadratureIsOrder, quadratureNips, &
    quadratureIsNips, quadratureAlpha, quadratureBeta, quadratureLambda, &
    isSpectral)
    CLASS(OneDimBasisOpt_), INTENT(INOUT) :: obj
    !! Finite element object
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! Continuity or conformity of basis function.
    !! The routine uses it to choose the reference element domain.
    !! H1, HDiv, HCurl, DG
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! Basis function family for interpolation.
    !! The routine uses it to choose the reference element domain.
    !! LagrangeInterpolation, LagrangePolynomial
    !! SerendipityInterpolation, SerendipityPolynomial
    !! HierarchyInterpolation, HierarchyPolynomial
    !! OrthogonalInterpolation, OrthogonalPolynomial
    !! HermitInterpolation, HermitPolynomial
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fetype
    !! Finite element type
    !! Default is Scalar, For HDiv and Hcurl it should be Vector
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ipType
    !! Interpolation point type.
    !! You must give it when `baseInterpolation` is LagrangePolynomial.
    !! The default `ipType` is Equidistance.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! Basis type: Legendre, Lobatto, Ultraspherical,
    !! Jacobi, Monomial
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameters
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dofType
    !! degree of freedom type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: transformType
    !! transformation type, from reference element to physical element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! Isotropic Order of finite element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType
    !! Quadrature type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder
    !! Accuracy of quadrature rule
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsOrder
    !! If true, then `quadratureOrder` sets the size of the rule
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureNips
    !! Number of integration points
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsNips
    !! If true, then `quadratureNips` sets the size of the rule
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha
    !! Jacobi parameter for quadrature
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta
    !! Jacobi parameter for quadrature
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda
    !! Ultraspherical parameter for quadrature
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSpectral
    !! If true, the quadrature points are the interpolation points
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reset the object to its default state
!
! Resets every parameter of `obj` to its default value.
! It resets the quadrature options too.
! It also deallocates the work arrays, such as the interpolation points.
!
! Changes:
!   - 2026-12-16: Reset `isInit`, `dofType`, `transformType` and
!     `cellOrient`, and deallocate the work arrays
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/Deallocate_test_1.F90)
! - [test 2](|classes|OneDimBasisOpt/examples/Deallocate_test_2.F90)
!   with `dofType` and `transformType`
!
! See also: [[obj_Copy]], [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(OneDimBasisOpt_), INTENT(inout) :: obj
    !! Basis options object to reset
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   Copy
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Copy one OneDimBasisOpt object into another
!
! Copies every parameter of `obj2` into `obj`.
! It copies the quadrature options too.
!
! It also copies the work arrays, such as the interpolation points.
! If a work array of `obj2` is not allocated, the routine deallocates
! that array in `obj`.
!
! Changes:
!   - 2026-12-16: Copy `isInit`, `dofType`, `transformType`,
!     `cellOrient` and the work arrays
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/Copy_test_1.F90)
! - [test 2](|classes|OneDimBasisOpt/examples/Copy_test_2.F90)
!   with the interpolation points
!
! See also: [[obj_Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(OneDimBasisOpt_), INTENT(inout) :: obj
    !! Object that receives the copy
    CLASS(OneDimBasisOpt_), INTENT(in) :: obj2
    !! Object to copy from
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-17
! summary:  Display the contents of the object
!
! Prints the message `msg`, then the options of the object and its
! quadrature options.
!
! Changes:
!   - 2026-12-16: Print `isSpectral`, `dofType`, `transformType`,
!     `cellOrient` and `feType_char`
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/Display_test_1.F90)
! - [test 2](|classes|OneDimBasisOpt/examples/Display_test_2.F90)
!   with a file unit

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(OneDimBasisOpt_), INTENT(IN) :: obj
    !! Basis options object
    CHARACTER(*), INTENT(IN) :: msg
    !! Message printed before the contents
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! Unit number of the output file.
    !! The default is the standard output.
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   SetParam
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-17
! summary:  Set the parameters in the OneDimBasisOpt object
!
! Sets the parameters you pass and leaves the others unchanged.
! Every argument except `obj` is optional.
!
! The routine stores the strings `baseContinuity`, `baseInterpolation`
! and `refElemDomain` in upper case.
! It keeps the first 2, 4 and 1 characters, respectively.
! It hands the quadrature arguments to the quadrature options of the
! object.
!
! If you pass `order`, the routine also sets `tdof` to `order + 1`.
! If `isSpectral` is true and the interpolation is `"LAGR"`, the
! quadrature rule then gets `tdof` points.
!
! The object keeps the coefficients of the Lagrange polynomials.
! They depend on `order`, `ipType`, `basisType`, `alpha`, `beta` and
! `lambda`.
! If you pass one of these, the routine sets `firstCall` to `.TRUE.`.
! The next evaluation then computes the coefficients again.
! If you also pass `firstCall`, its value wins.
!
! @warning
! Do not pass `firstCall=.FALSE.` together with one of these options.
! The object then keeps coefficients that do not match the options.
! @endwarning
!
! Debug builds check that `baseInterpolation` has 4 letters or more
! and `baseContinuity` 2 letters or more.
!
! Changes:
!   - 2026-12-16: Update `tdof`, `firstCall` and the spectral quadrature
!     rule when `order` is present
!   - 2026-12-16: Set `firstCall` when `ipType`, `basisType`, `alpha`,
!     `beta` or `lambda` is present
!   - 2026-12-22: Debug check of the length of `baseInterpolation` and
!     `baseContinuity`
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/SetParam_test_1.F90)
! - [test 2](|classes|OneDimBasisOpt/examples/SetParam_test_2.F90)
!   with `order`
!
! See also: [[obj_GetParam]], [[obj_SetOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetParam( &
    obj, order, fetype, ipType, basisType, alpha, beta, lambda, &
    refElemDomain, baseContinuity, baseInterpolation, firstCall, &
    quadratureType, quadratureOrder, quadratureNips, quadratureAlpha, &
    quadratureBeta, quadratureLambda, dofType, transformType, isSpectral)
    CLASS(OneDimBasisOpt_), INTENT(INOUT) :: obj
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! order of element (isotropic order).
    !! It also sets `tdof` to `order + 1`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fetype
    !! finite element type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ipType
    !! interpolation point type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! Basis type in x, y, and z directions
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
    CHARACTER(*), OPTIONAL, INTENT(IN) :: baseContinuity
    !! String name of type of continuity used for basis functions
    CHARACTER(*), OPTIONAL, INTENT(IN) :: baseInterpolation
    !! String name of type of interpolation used for basis functions
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refElemDomain
    !! Domain of reference element
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If true, the next call builds the shape functions from scratch
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType
    !! Quadrature type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder
    !! Quadrature order
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureNips
    !! Number of integration points
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha
    !! Quadrature alpha parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta
    !! Quadrature beta parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda
    !! Quadrature lambda parameter
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dofType
    !! Degree of freedom type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: transformType
    !! Transformation type
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSpectral
    !! If true, the quadrature points are the interpolation points
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                              SetOrder
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-17
! summary: Set the order of the basis functions
!
! Sets the order of the basis functions.
! It also sets the total number of degrees of freedom `tdof` to
! `order + 1`.
! It sets `firstCall` to `.TRUE.`, so the next evaluation starts afresh.
!
! If `isSpectral` is true and the interpolation is `"LAGR"`, the
! quadrature rule gets `tdof` points.
!
! @note
! In all other cases, this routine does not change the quadrature rule.
! Call [[obj_SetQuadratureOrder]] if the rule must follow the new order.
! @endnote
!
! Changes:
!   - 2026-12-16: Update the quadrature rule of a spectral object
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/SetOrder_test_1.F90)
! - [test 2](|classes|OneDimBasisOpt/examples/SetOrder_test_2.F90)
!   with `isSpectral`
!
! See also: [[obj_SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder(obj, order)
    CLASS(OneDimBasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object
    INTEGER(I4B), INTENT(IN) :: order
    !! Order of the basis functions
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                               SetQuadratureOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-17
! summary: Set the order of the quadrature rule
!
! Sets the order of the quadrature rule.
!
! If `isSpectral` is true and the interpolation is `"LAGR"`, the
! rule uses one point per degree of freedom (`tdof`) instead.
! In that case the routine ignores `order`.
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/SetQuadratureOrder_test_1.F90)
!
! See also: [[obj_SetQuadratureType]], [[obj_SetOrder]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureOrder(obj, order)
    CLASS(OneDimBasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object
    INTEGER(I4B), INTENT(IN) :: order
    !! Order of the quadrature rule
  END SUBROUTINE obj_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                               SetQuadratureType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-17
! summary: Set the quadrature type
!
! Sets the type of the quadrature rule.
! You can also set the Jacobi or ultraspherical parameters of the rule.
!
! If `isSpectral` is true and the interpolation is `"LAGR"`, the
! quadrature type follows the interpolation point type `ipType`.
! In that case the routine ignores `quadratureType`.
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/SetQuadratureType_test_1.F90)
!
! See also: [[obj_SetQuadratureOrder]], [[obj_SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureType( &
    obj, quadratureType, alpha, beta, lambda)
    CLASS(OneDimBasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! Quadrature type
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! `alpha` and `beta` are Jacobi parameters of the quadrature rule.
    !! `lambda` is the ultraspherical parameter.
  END SUBROUTINE obj_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  GetParam
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the parameters stored in the object
!
! Returns the values of the parameters you ask for.
! Every argument except `obj` is optional.
! The routine fills the arguments you pass and leaves the rest alone.
! The quadrature arguments come from the quadrature options of the
! object.
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/GetParam_test_1.F90)
!
! See also: [[obj_SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_GetParam( &
    obj, order, tdof, fetype, ipType, basisType, alpha, beta, lambda, &
    refElemDomain, baseContinuity, baseInterpolation, firstCall, &
    quadratureType, quadratureOrder, quadratureNips, quadratureAlpha, &
    quadratureBeta, quadratureLambda, dofType, transformType)
    CLASS(OneDimBasisOpt_), INTENT(IN) :: obj
    !! Abstract one dimenstional finite element
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: order
    !! order of element (isotropic order)
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: tdof
    !! total degrees of freedom
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: fetype
    !! finite element type
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ipType
    !! interpolation point type
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: basisType
    !! Basis type in x, y, and z directions
    REAL(DFP), OPTIONAL, INTENT(OUT) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(OUT) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(OUT) :: lambda
    !! Ultraspherical parameter
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: baseContinuity
    !! String name of type of continuity used for basis functions
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: baseInterpolation
    !! String name of type of interpolation used for basis functions
    CHARACTER(*), OPTIONAL, INTENT(OUT) :: refElemDomain
    !! Domain of reference element
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: firstCall
    !! If true, the next call builds the shape functions from scratch
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: quadratureType
    !! Quadrature type
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: quadratureOrder
    !! Quadrature order
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: quadratureNips
    !! Number of integration points
    REAL(DFP), OPTIONAL, INTENT(OUT) :: quadratureAlpha
    !! Quadrature alpha parameter
    REAL(DFP), OPTIONAL, INTENT(OUT) :: quadratureBeta
    !! Quadrature beta parameter
    REAL(DFP), OPTIONAL, INTENT(OUT) :: quadratureLambda
    !! Quadrature lambda parameter
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: transformType
    !! Transformation type
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: dofType
    !! Degree of freedom type
  END SUBROUTINE obj_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetBaseContinuity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-17
! summary: Get the continuity of the basis functions
!
! Returns the two-letter continuity code stored in the object.
! The code is one of `"H1"`, `"HC"`, `"HD"` or `"DG"`, in upper case.
! The default is `"H1"`.
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/GetBaseContinuity_test_1.F90)
!
! See also: [[obj_SetParam]], [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetBaseContinuity(obj) RESULT(ans)
    CLASS(OneDimBasisOpt_), INTENT(IN) :: obj
    !! Object from which to get `baseContinuity`
    CHARACTER(2) :: ans
    !! The `baseContinuity` value
  END FUNCTION obj_GetBaseContinuity
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetBaseInterpolation
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-17
! summary: Get the interpolation family of the basis functions
!
! Returns the four-letter interpolation code stored in the object.
! For example, `"LAGR"` stands for Lagrange.
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/GetBaseInterpolation_test_1.F90)
!
! See also: [[obj_SetParam]], [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetBaseInterpolation(obj) RESULT(ans)
    CLASS(OneDimBasisOpt_), INTENT(IN) :: obj
    !! Basis options object
    CHARACTER(4) :: ans
    !! Interpolation code in upper case
  END FUNCTION obj_GetBaseInterpolation
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetQuadraturePoints
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-19
! summary:  Get the quadrature points
!
! Builds the quadrature points from the quadrature options of the
! object and returns them in `quad`.
!
! Changes:
!   - 2026-12-16: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/GetQuadraturePoints_test_1.F90)
! - [test 2](|classes|OneDimBasisOpt/examples/GetQuadraturePoints_test_2.F90)
!   with an `INTENT(IN)` object
!
! See also: [[obj_GetQuadratureOrder]], [[obj_GetTotalQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetQuadraturePoints(obj, quad)
    CLASS(OneDimBasisOpt_), INTENT(IN) :: obj
    !! Basis options object
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points
  END SUBROUTINE obj_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetQuadratureOrder
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-19
! summary:  Get the quadrature order
!
! Returns the order of the quadrature rule of the object.
!
! Changes:
!   - 2026-12-16: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/GetQuadratureOrder_test_1.F90)
!
! See also: [[obj_SetQuadratureOrder]], [[obj_GetQuadraturePoints]]

INTERFACE
  MODULE FUNCTION obj_GetQuadratureOrder(obj) RESULT(ans)
    CLASS(OneDimBasisOpt_), INTENT(IN) :: obj
    !! Basis options object
    INTEGER(I4B) :: ans
    !! Order of the quadrature rule
  END FUNCTION obj_GetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetQuadraturePoints
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-05-14
! summary:  Get the interpolation points
!
! Copies the interpolation points of the object into `xij`.
! Each column holds one point.
! The points are in the order vertices first, then internal points.
! The routine writes one row and `tdof` columns.
!
! @note
! Call [[Lagrange_GetLocalElemShapeData]] first.
! Before that call, the object holds no points.
! Call it again after you change the order.
! @endnote
!
! Changes:
!   - 2026-12-16: Return the number of points in `nrow` and `ncol`,
!     not the size of the work array
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/GetInterpolationPoints_test_1.F90)
! - [test 2](|classes|OneDimBasisOpt/examples/GetInterpolationPoints_test_2.F90)
!   with a lower order
!
! See also: [[obj_GetInterpolationPoint]]

INTERFACE
  MODULE SUBROUTINE obj_GetInterpolationPoints(obj, xij, nrow, ncol)
    CLASS(OneDimBasisOpt_), INTENT(IN) :: obj
    !! Basis options object
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Interpolation points.
    !! It must hold at least `nrow` rows and `ncol` columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written to `xij`.
    !! `nrow` is 1 and `ncol` is `tdof`.
  END SUBROUTINE obj_GetInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                              GetInterpolationPoint@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-08-30
! summary: Get an interpolation point
!
! Returns the coordinate of one interpolation point.
!
! @note
! Call [[Lagrange_GetLocalElemShapeData]] first.
! Before that call, the object holds no points.
! @endnote
!
! Changes:
!   - 2026-12-16: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/GetInterpolationPoint_test_1.F90)
!
! See also: [[obj_GetInterpolationPoints]]

INTERFACE
  MODULE FUNCTION obj_GetInterpolationPoint(obj, indx) RESULT(ans)
    CLASS(OneDimBasisOpt_), INTENT(IN) :: obj
    !! Basis options object
    INTEGER(I4B), INTENT(IN) :: indx
    !! Index of the interpolation point.
    !! `indx=1,2` are the left and right end points.
    !! `indx=3,4,...` are the internal points.
    REAL(DFP) :: ans
    !! Coordinate of the point
  END FUNCTION obj_GetInterpolationPoint
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetTotalQuadraturePoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-21
! summary:  Get total number of quadrature points
!
! Returns the number of points of the quadrature rule of the object.
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/GetTotalQuadraturePoints_test_1.F90)
!
! See also: [[obj_GetQuadraturePoints]], [[obj_GetQuadratureOrder]]

INTERFACE
  MODULE FUNCTION obj_GetTotalQuadraturePoints(obj) RESULT(ans)
    CLASS(OneDimBasisOpt_), INTENT(IN) :: obj
    !! Basis options object
    INTEGER(I4B) :: ans
    !! Number of quadrature points
  END FUNCTION obj_GetTotalQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetCaseName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the case name of the basis
!
! Returns the continuity code followed by the interpolation code.
! For example, `"H1"` and `"LAGR"` give `"H1LAGR"`.
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/GetCaseName_test_1.F90)
!
! See also: [[obj_GetBaseContinuity]], [[obj_GetBaseInterpolation]]

INTERFACE
  MODULE FUNCTION obj_GetCaseName(obj) RESULT(ans)
    CLASS(OneDimBasisOpt_), INTENT(IN) :: obj
    !! Basis options object
    CHARACTER(:), ALLOCATABLE :: ans
    !! Case name, continuity code followed by interpolation code
  END FUNCTION obj_GetCaseName
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  GetOrder
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the order of the basis functions
!
! Returns the order of the basis functions stored in the object.
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/GetOrder_test_1.F90)
!
! See also: [[obj_SetOrder]], [[obj_GetTotalDOF]]

INTERFACE
  MODULE FUNCTION obj_GetOrder(obj) RESULT(ans)
    CLASS(OneDimBasisOpt_), INTENT(IN) :: obj
    !! Basis options object
    INTEGER(I4B) :: ans
    !! Order of the basis functions
  END FUNCTION obj_GetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetTotalDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-22
! summary: Get total degrees of freedom
!
! Returns the total number of degrees of freedom `tdof` of the object.
! For a line element, `tdof` is `order + 1`.
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/GetTotalDOF_test_1.F90)
!
! See also: [[obj_GetOrder]], [[obj_SetOrder]]

INTERFACE
  MODULE FUNCTION obj_GetTotalDOF(obj) RESULT(ans)
    CLASS(OneDimBasisOpt_), INTENT(IN) :: obj
    !! Basis options object
    INTEGER(I4B) :: ans
    !! Total number of degrees of freedom
  END FUNCTION obj_GetTotalDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                  Lagrange_GetLocalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-15
! summary:  Get local element shape data shape data for lagrange
!
! Computes the Lagrange shape data of the reference line element.
! It fills the quadrature weights, the shape functions `N`, their
! gradients `dNdXi` and their Laplacians `NLaplacian` in `elemsd`.
! It evaluates them at the points of `quad`.
!
! The shape functions use the order, the interpolation point type and
! the basis type stored in `obj`.
! The interpolation points are also stored in `obj`.
! You can read them with [[obj_GetInterpolationPoints]].
!
! The first call computes the coefficients of the Lagrange polynomials
! and stores them in `obj`.
! Later calls reuse them, also with other points in `quad`.
! [[obj_SetOrder]] and [[obj_SetParam]] mark them for a new computation.
!
! @note
! The routine gives `elemsd` one node per degree of freedom of `obj`.
! The call needs `obj` to hold a positive `tdof`.
! @endnote
!
! Changes:
!   - 2026-12-16: Reuse the stored coefficients after the first call
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/Lagrange_GetLocalElemShapeData_test_1.F90)
! - [test 2](|classes|OneDimBasisOpt/examples/Lagrange_GetLocalElemShapeData_test_2.F90)
!   with repeated calls and changed options
!
! See also: [[obj_GetInterpolationPoints]], [[obj_GetQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE Lagrange_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(OneDimBasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data that receives the result
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points at which to compute the shape functions
  END SUBROUTINE Lagrange_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                              Hierarchical_GetLocalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-15
! summary:  Get local element shape data for the hierarchical basis
!
! Computes the hierarchical shape data of the reference line element.
! It fills the quadrature weights, the shape functions `N` and their
! gradients `dNdXi` in `elemsd`.
! It evaluates them at the points of `quad`.
!
! The shape functions use the order, the reference domain and the cell
! orientation stored in `obj`.
!
! @note
! The routine gives `elemsd` one node per degree of freedom of `obj`.
! The call needs `obj` to hold a positive `tdof`.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/Hierarchical_GetLocalElemShapeData_test_1.F90)
!
! See also: [[Lagrange_GetLocalElemShapeData]],
! [[Orthogonal_GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE Hierarchical_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(OneDimBasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data that receives the result
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points at which to compute the shape functions
  END SUBROUTINE Hierarchical_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                Orthogonal_GetLocalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-15
! summary:  Get local element shape data for the orthogonal basis
!
! Computes the orthogonal-polynomial shape data of the reference line
! element.
! It fills the quadrature weights, the shape functions `N` and their
! gradients `dNdXi` in `elemsd`.
! It evaluates them at the points of `quad`.
!
! The shape functions use the order, the basis type and the reference
! domain stored in `obj`.
! The polynomial parameters `alpha`, `beta` and `lambda` of `obj` also
! apply.
!
! @note
! The routine gives `elemsd` one node per degree of freedom of `obj`.
! The call needs `obj` to hold a positive `tdof`.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/Orthogonal_GetLocalElemShapeData_test_1.F90)
!
! See also: [[Lagrange_GetLocalElemShapeData]],
! [[Hierarchical_GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE Orthogonal_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(OneDimBasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data that receives the result
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points at which to compute the shape functions
  END SUBROUTINE Orthogonal_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetRefElemCoord@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-13
! summary: Get the reference element coordinates
!
! Copies the coordinates of the reference line element into `ans`.
! The result has one row and two columns.
! The columns hold the two end points of the element.
! The routine sets `nrow` to 1 and `ncol` to 2.
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/GetRefElemCoord_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_GetRefElemCoord(obj, ans, nrow, ncol)
    CLASS(OneDimBasisOpt_), INTENT(IN) :: obj
    !! Basis options object
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Reference element coordinates.
    !! It must hold at least 1 row and 2 columns.
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of rows written to `ans`, always 1
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of columns written to `ans`, always 2
  END SUBROUTINE obj_GetRefElemCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary: Import OneDimBasisOpt_ from a toml table
!
! Reads the options from `table` and initiates `obj` with them.
! A key that is missing takes its default value from
! [[TypeOneDimBasisOpt]].
!
! The routine reads these keys from `table`.
!
! - `baseInterpolation`, `baseContinuity`
! - `ipType`, `basisType`, `alpha`, `beta`, `lambda`
! - `order`, `feType`, `isSpectral`
!
! If `isSpectral` is false, the routine also reads the quadrature
! options.
! It takes them from the sub-table named by `quadOptName`.
! The default name is `quadOpt`.
! The routine skips the quadrature options when that sub-table is
! missing.
!
! An unknown name in `ipType` is an error in debug builds.
!
! Changes:
!   - 2026-12-23: Debug builds check the name in `ipType`
!
! Examples
!
! - [test 1](|classes|OneDimBasisOpt/examples/ImportFromToml_test_1.F90)
! - [test 5](|classes|OneDimBasisOpt/examples/ImportFromToml_test_5.F90)
!   with an unknown name in `ipType`
!
! See also: [[obj_ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(OneDimBasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! Toml table that holds the keys
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary:  Import OneDimBasisOpt_ from a toml file
!
! Reads the toml file, finds the table named `tomlName` and imports
! `obj` from it.
! Give the file as `afile` or as `filename`.
! The keys are the same as for [[obj_ImportFromToml1]].
! If `printToml` is true, it also prints the table on the screen.
!
! Changes:
!   - 2026-12-16: `printToml` prints the table; before, it had no effect
!
! Examples
!
! - [test 2](|classes|OneDimBasisOpt/examples/ImportFromToml_test_2.F90)
!   reads the table `basis` of `ImportFromToml_test_2.toml`
! - [test 3](|classes|OneDimBasisOpt/examples/ImportFromToml_test_3.F90)
!   reads a sample file that lists every key
! - [test 4](|classes|OneDimBasisOpt/examples/ImportFromToml_test_4.F90)
!   with `printToml`
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, &
                                        filename, printToml)
    CLASS(OneDimBasisOpt_), INTENT(INOUT) :: obj
    !! Basis options object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! Name of the table to read
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! Open toml file
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! Name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! If true, print the table on the screen.
    !! The default is false.
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

END MODULE OneDimBasisOpt_Class
