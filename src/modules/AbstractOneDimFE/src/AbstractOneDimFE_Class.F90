! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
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

MODULE AbstractOneDimFE_Class
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: ElemShapeData_, QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE TxtFile_Class, ONLY: TxtFile_
USE tomlf, ONLY: toml_table
USE UserFunction_Class, ONLY: UserFunction_

IMPLICIT NONE
PRIVATE

PUBLIC :: AbstractOneDimFE_
PUBLIC :: AbstractOneDimFEPointer_
PUBLIC :: AbstractOneDimFEDeallocate
PUBLIC :: AbstractOneDimFEDisplay
PUBLIC :: AbstractOneDimFEInitiate
PUBLIC :: DEALLOCATE

CHARACTER(*), PARAMETER :: modName = "AbstractOneDimFE_Class"

!----------------------------------------------------------------------------
!                                                        AbstractOneDimFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Abstract class for a one-dimensional finite element
!
! `AbstractOneDimFE_` is the parent of the one-dimensional finite
! elements. It holds the options of the element in the component `opt`.
! Child types add the basis functions.
!
! Call `Initiate` before you use an object.
! `DEALLOCATE` resets it.

TYPE, ABSTRACT :: AbstractOneDimFE_
  ! PRIVATE
  LOGICAL(LGT) :: isInit = .FALSE.
  !! It is true after `Initiate` and false after `DEALLOCATE`
  TYPE(OneDimBasisOpt_) :: opt
  !! Options of the element: basis, order, reference element, quadrature

CONTAINS

  PRIVATE

  ! CONSTRUCTOR:
  !@ConstructorMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiates the element from its arguments
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Copy => obj_Copy
  !! Copies another element into this one
  GENERIC, PUBLIC :: ASSIGNMENT(=) => Copy
  !! Assignment `obj = obj2` calls `Copy`
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: DEALLOCATE => &
    obj_Deallocate
  !! Deallocates the data stored in an instance
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: IsInitiated => &
    obj_IsInitiated
  !! Returns true if `Initiate` has run on the element

  !IO:
  !@IOMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Displays the content of a finite element

  !IO:
  !@TomlMethods
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: ImportFromToml1 => &
    obj_ImportFromToml1
  !! Initiate from reading toml table
  PROCEDURE, NON_OVERRIDABLE, PASS(obj) :: ImportFromToml2 => &
    obj_ImportFromToml2
  !! Initiate from reading toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2

  ! SET:
  ! @SetMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Sets the parameters of finite element
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetOrder => obj_SetOrder
  !! Sets the order of an element that `Initiate` has already set up
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetQuadratureOrder => &
    obj_SetQuadratureOrder
  !! Set the quadrature order
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: SetQuadratureType => &
    obj_SetQuadratureType
  !! Set the quadrature type

  ! @GetMethods
  PROCEDURE, PASS(obj) :: GetTimeDOFValueFromSTFunction => &
    obj_GetTimeDOFValueFromSTFunction
  !! Get time degree of freedom values from space-time function
  PROCEDURE, PASS(obj) :: GetTimeDOFValueFromConstant => &
    obj_GetTimeDOFValueFromConstant
  !! Get time degree of freedom values of the constant function 1
  GENERIC, PUBLIC :: GetTimeDOFValue => &
    GetTimeDOFValueFromSTFunction, &
    GetTimeDOFValueFromConstant
  !! Generic method to get time dof values

  PROCEDURE, PUBLIC, PASS(obj) :: GetDOFValueFromTimeFunction => &
    obj_GetDOFValueFromTimeFunction
  !! Get  degree of freedom values from Time- function
  PROCEDURE, PUBLIC, PASS(obj) :: GetDOFValueFromSpaceFunction => &
    obj_GetDOFValueFromSpaceFunction
  !! Get  degree of freedom values from space- function
  PROCEDURE, PUBLIC, PASS(obj) :: GetDOFValueFromConstant => &
    obj_GetDOFValueFromConstant
  !! Get degree of freedom values of the constant function 1

  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Get local element shape data for Discontinuous Galerkin
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetLocalFacetElemShapeData => obj_GetLocalFacetElemShapeData
  !! Get local element shape data for cell element and local face number
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetGlobalElemShapeData => obj_GetGlobalElemShapeData
  !! Get global element shape data
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetGlobalElemShapeData2 => obj_GetGlobalElemShapeData2
  !! Get global element shape data
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetGlobalTimeElemShapeData => obj_GetGlobalTimeElemShapeData
  !! Get global element shape data for time element
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetGlobalTimeFacetElemShapeData => obj_GetGlobalTimeFacetElemShapeData
  !! Get global element shape data for facet time element
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetLocalShapeIntegral_ => obj_GetLocalShapeIntegral_
  !! Integral of the shape functions from -1 to points of the reference
  !! element
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetGlobalShapeIntegral_ => obj_GetGlobalShapeIntegral_
  !! Integral of the shape functions from the first vertex to points of
  !! the physical element
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetParam => obj_GetParam
  !! Sets the parameters of finite element
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetBaseInterpolation => &
    obj_GetBaseInterpolation

  !! Get base interpolation
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetBaseContinuity => &
    obj_GetBaseContinuity
  !! Get base continuity
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetOrder => obj_GetOrder
  !! Get the order of the finite element
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetTotalQuadraturePoints => obj_GetTotalQuadraturePoints

  ! GET:
  ! @QuadratureMethods
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetQuadraturePoints => &
    obj_GetQuadraturePoints
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: &
    GetInterpolationPoints => obj_GetInterpolationPoints
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: GetQuadratureOrder => &
    obj_GetQuadratureOrder
  !! Get quadrature order

END TYPE AbstractOneDimFE_

!----------------------------------------------------------------------------
!                                                   AbstractOneDimFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to an `AbstractOneDimFE_` object
!
! Use this type to build arrays of pointers to elements.
! The elements may have different child types.
! `Deallocate_Ptr_Vector` deallocates such an array.

TYPE :: AbstractOneDimFEPointer_
  CLASS(AbstractOneDimFE_), POINTER :: ptr => NULL()
  !! Pointer to the element. It points to nothing by default.
END TYPE AbstractOneDimFEPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Initiates an instance of the finite element
!
! Sets the options of `obj` from the arguments and marks it as initiated.
! The routine passes the arguments to the `Initiate` method of `obj%opt`.
! That method sets the defaults of the optional arguments.
!
! If `isSpectral` is true and the interpolation is Lagrange, the
! quadrature points are the interpolation points.
! The rule then has `order + 1` points.
! The routine ignores `quadratureType`, `quadratureOrder` and
! `quadratureNips` in this case.
!
! @note
! `AbstractOneDimFE_` is abstract. Call this routine on an object of a
! child type, such as `OneDimLagrangeFE_`.
! @endnote
!
! @note
! Give a Gauss type in `ipType` when `isSpectral` is true.
! The default `Equidistance` has no quadrature rule.
! @endnote
!
! Changes:
!   - 2026-12-17: Added optional argument `isSpectral`
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/Initiate_test_1.F90)
! - [test 2](|classes|AbstractOneDimFE/examples/Initiate_test_2.F90)
!   with `isSpectral`
!
! See also: [[OneDimBasisOpt_]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate( &
    obj, baseContinuity, baseInterpolation, feType, ipType, &
    basisType, alpha, beta, lambda, dofType, transformType, order, &
    quadratureType, quadratureOrder, quadratureIsOrder, quadratureNips, &
    quadratureIsNips, quadratureAlpha, quadratureBeta, quadratureLambda, &
    isSpectral)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! Finite element object
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! Continuity or conformity of the basis function.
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
    !! If true, the quadrature points are the interpolation points.
    !! The default is false.
  END SUBROUTINE obj_Initiate
END INTERFACE

INTERFACE AbstractOneDimFEInitiate
  MODULE PROCEDURE obj_Initiate
END INTERFACE AbstractOneDimFEInitiate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-22
! summary: Initiates an instance of the finite element by copying
!
! Copies the state and the options of `obj2` into `obj`.
! The assignment `obj = obj2` calls this routine.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/Copy_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! The element to initiate
    CLASS(AbstractOneDimFE_), INTENT(IN) :: obj2
    !! The element to copy
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-29
! summary: Deallocate the data
!
! Resets the options of `obj` and marks it as not initiated.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/Deallocate_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! The element to reset
  END SUBROUTINE obj_Deallocate
END INTERFACE

INTERFACE AbstractOneDimFEDeallocate
  MODULE PROCEDURE obj_Deallocate
END INTERFACE AbstractOneDimFEDeallocate

!----------------------------------------------------------------------------
!                                            IsInitiated@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-21
! summary: Returns true if `Initiate` has run on the element
!
! Returns the flag `obj%isInit`.
! It is true after `Initiate` and false after `DEALLOCATE`.
!
! Changes:
!   - 2026-12-17: `obj` is `INTENT(IN)`
!
! Returns:
!   ans : LOGICAL(LGT) - true if `Initiate` has run on `obj`
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/IsInitiated_test_1.F90)
! - [test 2](|classes|AbstractOneDimFE/examples/IsInitiated_test_2.F90)
!   with an `INTENT(IN)` element

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(AbstractOneDimFE_), INTENT(IN) :: obj
    !! The element to test
    LOGICAL(LGT) :: ans
    !! True if `Initiate` has run on the element
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-09-09
! summary:  Deallocate a vector of [[AbstractOneDimFEPointer_]]
!
! Deallocates each element that the pointers in `obj` point to.
! It then nullifies the pointers and deallocates `obj`.
! The routine skips pointers that are not associated.
!
! Changes:
!   - 2026-12-17: `obj` is `INTENT(INOUT)`
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(AbstractOneDimFEPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! The vector of pointers to deallocate
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE

INTERFACE AbstractOneDimFEDeallocate
  MODULE PROCEDURE Deallocate_Ptr_Vector
END INTERFACE AbstractOneDimFEDeallocate

INTERFACE DEALLOCATE
  MODULE PROCEDURE Deallocate_Ptr_Vector
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-14
! summary: Display the content
!
! Prints `msg`, then the flag `isInit`.
! If `isInit` is true, it also prints the options in `obj%opt`.
!
! @note
! `notFull` is reserved for future use. The routine does not read it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/Display_test_1.F90)

INTERFACE AbstractOneDimFEDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitno, notFull)
    CLASS(AbstractOneDimFE_), INTENT(IN) :: obj
    !! The element to display
    CHARACTER(*), INTENT(IN) :: msg
    !! Message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! Unit number of the output
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: notFull
    !! Reserved, not used
  END SUBROUTINE obj_Display
END INTERFACE AbstractOneDimFEDisplay

!----------------------------------------------------------------------------
!                                                        SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Set the parameters
!
! Sets the parameters you pass and leaves the others unchanged.
! Every argument except `obj` is optional.
! The routine passes the arguments to the `SetParam` method of `obj%opt`.
!
! If you pass `order`, the routine also updates the number of degrees of
! freedom.
! The rule of a spectral Lagrange element then gets `order + 1` points.
!
! @note
! `isSpectral` alone does not change the current quadrature rule.
! To make an element spectral, also pass `order`, and give the same Gauss
! type in `ipType` and `quadratureType`.
! @endnote
!
! Changes:
!   - 2026-12-17: Added optional argument `isSpectral`
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/SetParam_test_1.F90)
! - [test 2](|classes|AbstractOneDimFE/examples/SetParam_test_2.F90)
!   with `isSpectral`
!
! See also: [[obj_GetParam]], [[obj_SetOrder]], [[OneDimBasisOpt_]]

INTERFACE
  MODULE SUBROUTINE obj_SetParam( &
    obj, order, fetype, ipType, basisType, alpha, beta, lambda, &
    refElemDomain, baseContinuity, baseInterpolation, firstCall, &
    quadratureType, quadratureOrder, quadratureNips, quadratureAlpha, &
    quadratureBeta, quadratureLambda, dofType, transformType, isSpectral)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! AbstractOneDimFE object
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! order of element (isotropic order)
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
    !! If true, the routine builds the shape functions from scratch
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType
    !! Quadrature type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder
    !! Accuracy of quadrature rule
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureNips
    !! Number of integration points
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha
    !! Jacobi parameter for quadrature
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta
    !! Jacobi parameter for quadrature
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda
    !! Ultraspherical parameter for quadrature
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dofType
    !! Degree of freedom type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: transformType
    !! Transformation type, from reference element to physical element
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSpectral
    !! If true, the element is spectral.
    !! Its quadrature points are the interpolation points.
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-07-12
! summary: Set the order of the element
!
! Sets the order of the basis functions in `obj%opt`.
! It also updates the number of degrees of freedom and makes the next
! evaluation of the shape functions start afresh.
!
! The rule of a spectral Lagrange element then gets `order + 1` points.
!
! @note
! For other elements, this routine does not change the quadrature rule.
! Call [[obj_SetQuadratureOrder]] if the rule must follow the new order.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/SetOrder_test_1.F90)
!
! See also: [[obj_SetParam]], [[OneDimBasisOpt_]]

INTERFACE
  MODULE SUBROUTINE obj_SetOrder(obj, order)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! The element
    INTEGER(I4B), INTENT(IN) :: order
    !! Order of the basis functions
  END SUBROUTINE obj_SetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                              SetQuadratureOrder@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-21
! summary: Set the order of the quadrature rule
!
! Sets the order of the quadrature rule in `obj%opt`.
! The rule for a spectral Lagrange element may ignore `order`.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/SetQuadratureOrder_test_1.F90)
!
! See also: [[obj_SetQuadratureType]], [[obj_SetOrder]],
! [[OneDimBasisOpt_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureOrder(obj, order)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! The element
    INTEGER(I4B), INTENT(IN) :: order
    !! Order of the quadrature rule
  END SUBROUTINE obj_SetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                               SetQuadratureType@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-21
! summary: Set the type of the quadrature rule
!
! Sets the type of the quadrature rule in `obj%opt`.
! You can also set the Jacobi or ultraspherical parameters of the rule.
!
! The quadrature type of a spectral Lagrange element is its interpolation
! point type.
! The routine ignores `quadratureType` for such an element.
!
! Changes:
!   - 2026-12-17: Added the binding `SetQuadratureType`
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/SetQuadratureType_test_1.F90)
!
! See also: [[obj_SetQuadratureOrder]], [[obj_SetParam]],
! [[OneDimBasisOpt_]]

INTERFACE
  MODULE SUBROUTINE obj_SetQuadratureType( &
    obj, quadratureType, alpha, beta, lambda)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! The element
    INTEGER(I4B), INTENT(IN) :: quadratureType
    !! Quadrature type
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! `alpha` and `beta` are Jacobi parameters of the quadrature rule.
    !! `lambda` is the ultraspherical parameter.
  END SUBROUTINE obj_SetQuadratureType
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetTimeDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-02
! summary: Get the time dof values of the constant function 1
!
! Computes the degrees of freedom of the constant function `1` on a
! time element.
! The routine projects the function onto the basis functions of the
! element in the L2 sense.
!
! If `onlyFaceBubble` is true, the routine subtracts the linear
! interpolation of the vertex values first.
! It then returns the dofs of the interior (bubble) functions alone.
! Otherwise it returns the dofs of all basis functions.
!
! @note
! The function is always `1`. Scale `ans` to get another constant.
! @endnote
!
! @note
! `times` and `icompo` are reserved for future use.
! The routine does not read them.
! @endnote
!
! Changes:
!   - 2026-12-17: `onlyFaceBubble` is false when you leave it out.
!
! Examples
!
! - [test 2](|classes|AbstractOneDimFE/examples/GetTimeDOFValue_test_2.F90)
! - [test 3](|classes|AbstractOneDimFE/examples/GetTimeDOFValue_test_3.F90)
!   without `onlyFaceBubble`
!
! See also: [[obj_GetTimeDOFValueFromSTFunction]],
! [[obj_GetDOFValueFromConstant]]

INTERFACE
  MODULE SUBROUTINE obj_GetTimeDOFValueFromConstant( &
    obj, elemsd, times, ans, tsize, massMat, ipiv, funcValue, &
    onlyFaceBubble, icompo)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! The element
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Time element shape data
    REAL(DFP), INTENT(IN) :: times(:)
    !! Reserved, not used.
    !! Time coordinates of the two vertices.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! The dof values. The routine writes `ans(1:tsize)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values written in `ans`
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! Its size should be at least `elemsd%nns` by `elemsd%nns`.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the pivot indices of the LU decomposition.
    !! Its size should be at least `elemsd%nns`.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for the function values at the quadrature points.
    !! Its size should be at least `elemsd%nips`.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyFaceBubble
    !! If true, return the dofs of the interior functions alone.
    !! Default is false.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Reserved, not used
  END SUBROUTINE obj_GetTimeDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetDOFValue@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-01
! summary: Get the time dof values of a space-time function
!
! Computes the degrees of freedom of a space-time function on a time
! element, at the fixed space point `x`.
! The routine projects the function onto the basis functions of the
! element in the L2 sense.
!
! The function `func` takes four arguments.
! The first `nsd` of them are the coordinates in `x`.
! The fourth is the time.
!
! If `onlyFaceBubble` is true, the routine subtracts the linear
! interpolation of the vertex values first.
! It then returns the dofs of the interior (bubble) functions alone.
! Otherwise it returns the dofs of all basis functions.
!
! @note
! `icompo` is reserved for future use. The routine does not read it.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetTimeDOFValue_test_1.F90)
!
! See also: [[obj_GetTimeDOFValueFromConstant]],
! [[obj_GetDOFValueFromTimeFunction]]

INTERFACE
  MODULE SUBROUTINE obj_GetTimeDOFValueFromSTFunction( &
    obj, elemsd, x, nsd, times, func, ans, tsize, massMat, ipiv, funcValue, &
    onlyFaceBubble, icompo)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! The element
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Time element shape data
    REAL(DFP), INTENT(IN) :: x(:)
    !! Coordinates of the space point.
    !! The routine reads `x(1:nsd)`.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! Number of space dimensions
    REAL(DFP), INTENT(IN) :: times(:)
    !! Time coordinates of the two vertices, `[t1, t2]`
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Space-time function with four arguments
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! The dof values. The routine writes `ans(1:tsize)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values written in `ans`
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! Its size should be at least `elemsd%nns` by `elemsd%nns`.
    INTEGER(I4B), INTENT(OUT) :: ipiv(:)
    !! Work array for the pivot indices of the LU decomposition.
    !! Its size should be at least `elemsd%nns`.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for the function values at the quadrature points.
    !! Its size should be at least `elemsd%nips`.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return the dofs of the interior functions alone
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Reserved, not used
  END SUBROUTINE obj_GetTimeDOFValueFromSTFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-02
! summary: Get the dof values of the constant function 1
!
! Computes the degrees of freedom of the constant function `1` on the
! element.
! The routine projects the function onto the basis functions of the
! element in the L2 sense.
!
! If `onlyFaceBubble` is true, the routine subtracts the interpolation
! of the vertex values first.
! It then returns the dofs of the interior (bubble) functions alone.
! Otherwise it returns the dofs of all basis functions.
!
! @note
! The function is always `1`. Scale `ans` to get another constant.
! @endnote
!
! @note
! `times` and `icompo` are reserved for future use.
! The routine does not read them.
! @endnote
!
! Changes:
!   - 2026-12-17: subtracts the vertex interpolation when
!     `onlyFaceBubble` is true.
!   - 2026-12-17: `onlyFaceBubble` is false when you leave it out.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetDOFValueFromConstant_test_1.F90)
! - [test 2](|classes|AbstractOneDimFE/examples/GetDOFValueFromConstant_test_2.F90)
!   without `onlyFaceBubble`
!
! See also: [[obj_GetTimeDOFValueFromConstant]],
! [[obj_GetDOFValueFromSpaceFunction]]

INTERFACE
  MODULE SUBROUTINE obj_GetDOFValueFromConstant( &
    obj, elemsd, times, ans, tsize, massMat, ipiv, funcValue, &
    onlyFaceBubble, icompo)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! The element
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Element shape data
    REAL(DFP), INTENT(IN) :: times(:)
    !! Reserved, not used
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! The dof values. The routine writes `ans(1:tsize)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values written in `ans`
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! Its size should be at least `elemsd%nns` by `elemsd%nns`.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Work array for the pivot indices of the LU decomposition.
    !! Its size should be at least `elemsd%nns`.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for the function values at the quadrature points.
    !! Its size should be at least `elemsd%nips`.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyFaceBubble
    !! If true, return the dofs of the interior functions alone.
    !! Default is false.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Reserved, not used
  END SUBROUTINE obj_GetDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetDOFValue@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-01
! summary: Get the dof values of a function of space
!
! Computes the degrees of freedom of a function of one space variable
! on the element.
! The function `func` takes one argument, the space coordinate.
!
! The routine subtracts the interpolation of the vertex values from the
! function.
! The L2 projection of the rest gives the dofs of the interior (bubble)
! functions.
!
! If `onlyFaceBubble` is true, the routine returns the dofs of the
! interior functions alone.
!
! If `onlyFaceBubble` is false, the routine returns the vertex values
! first, in `ans(1:2)`.
! The dofs of the interior functions follow, if the element has any.
!
! Changes:
!   - 2026-12-17: subtracts the vertex interpolation also when
!     `onlyFaceBubble` is false.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetDOFValueFromSpaceFunction_test_1.F90)
!
! See also: [[obj_GetDOFValueFromTimeFunction]],
! [[obj_GetDOFValueFromConstant]]

INTERFACE
  MODULE SUBROUTINE obj_GetDOFValueFromSpaceFunction( &
    obj, elemsd, x, func, ans, tsize, massMat, ipiv, funcValue, &
    onlyFaceBubble)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! The element
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Space element shape data
    REAL(DFP), INTENT(IN) :: x(:)
    !! Coordinates of the two vertices of the element, `[x1, x2]`
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Function of space with one argument
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! The dof values. The routine writes `ans(1:tsize)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values written in `ans`
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! Its size should be at least `elemsd%nns` by `elemsd%nns`.
    INTEGER(I4B), INTENT(OUT) :: ipiv(:)
    !! Work array for the pivot indices of the LU decomposition.
    !! Its size should be at least `elemsd%nns`.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for the function values at the quadrature points.
    !! Its size should be at least `elemsd%nips`.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return the dofs of the interior functions alone
  END SUBROUTINE obj_GetDOFValueFromSpaceFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetDOFValueFromTimeFunction@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-01
! summary: Get the dof values of a function of time
!
! Computes the degrees of freedom of a function of time on a time
! element.
! The function `func` takes one argument, the time.
!
! The routine subtracts the interpolation of the vertex values from the
! function.
! The L2 projection of the rest gives the dofs of the interior (bubble)
! functions.
!
! If `onlyFaceBubble` is true, the routine returns the dofs of the
! interior functions alone.
!
! If `onlyFaceBubble` is false, the routine returns the vertex values
! first, in `ans(1:2)`.
! The dofs of the interior functions follow, if the element has any.
!
! Changes:
!   - 2026-12-17: subtracts the vertex interpolation also when
!     `onlyFaceBubble` is false.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetDOFValueFromTimeFunction_test_1.F90)
!
! See also: [[obj_GetDOFValueFromSpaceFunction]],
! [[obj_GetTimeDOFValueFromSTFunction]]

INTERFACE
  MODULE SUBROUTINE obj_GetDOFValueFromTimeFunction( &
    obj, elemsd, times, func, ans, tsize, massMat, ipiv, funcValue, &
    onlyFaceBubble)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! The element
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Time element shape data
    REAL(DFP), INTENT(IN) :: times(:)
    !! Time coordinates of the two vertices, `[t1, t2]`
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Function of time with one argument
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! The dof values. The routine writes `ans(1:tsize)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values written in `ans`
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Work array for the mass matrix.
    !! Its size should be at least `elemsd%nns` by `elemsd%nns`.
    INTEGER(I4B), INTENT(OUT) :: ipiv(:)
    !! Work array for the pivot indices of the LU decomposition.
    !! Its size should be at least `elemsd%nns`.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Work array for the function values at the quadrature points.
    !! Its size should be at least `elemsd%nips`.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return the dofs of the interior functions alone
  END SUBROUTINE obj_GetDOFValueFromTimeFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetParam@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-27
! summary: Get the parameters
!
! Returns the values of the parameters you ask for.
! Every argument except `obj` is optional.
! The routine fills the arguments you pass and leaves the rest alone.
! Most values come from `obj%opt`.
!
! `quadratureNips` is the value of [[obj_GetTotalQuadraturePoints]].
! It is right whether the order or the number of points defines the rule.
!
! @note
! Initiate the element before you ask for `quadratureNips`.
! @endnote
!
! Changes:
!   - 2026-12-17: sets `quadratureNips`.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetParam_test_1.F90)
!
! See also: [[obj_SetParam]], [[obj_GetTotalQuadraturePoints]],
! [[OneDimBasisOpt_]]

INTERFACE
  MODULE SUBROUTINE obj_GetParam( &
    obj, order, fetype, ipType, basisType, alpha, beta, lambda, &
    refElemDomain, baseContinuity, baseInterpolation, firstCall, &
    isInitiated, quadratureType, quadratureOrder, quadratureNips, &
    quadratureAlpha, quadratureBeta, quadratureLambda, dofType, &
    transformType)
    CLASS(AbstractOneDimFE_), INTENT(IN) :: obj
    !! The element
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: order
    !! order of element (isotropic order)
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
    LOGICAL(LGT), OPTIONAL, INTENT(OUT) :: isInitiated
    !! True if `Initiate` has run on the element
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: quadratureType
    !! Quadrature type
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: quadratureOrder
    !! Accuracy of quadrature rule
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: quadratureNips
    !! Number of integration points
    REAL(DFP), OPTIONAL, INTENT(OUT) :: quadratureAlpha
    !! Jacobi parameter for quadrature
    REAL(DFP), OPTIONAL, INTENT(OUT) :: quadratureBeta
    !! Jacobi parameter for quadrature
    REAL(DFP), OPTIONAL, INTENT(OUT) :: quadratureLambda
    !! Ultraspherical parameter for quadrature
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: dofType
    !! Degree of freedom type
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: transformType
    !! Transformation type, from reference element to physical element
  END SUBROUTINE obj_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetLocalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-15
! summary:  Get the shape data of the reference element
!
! Computes the shape functions and their derivatives on the reference
! element. It uses the points of `quad` and stores the result in
! `elemsd`.
!
! @note
! A child class must override this routine. In debug builds, the
! version in this class raises an error.
! @endnote
!
! See also: [[obj_GetLocalFacetElemShapeData]],
! [[obj_GetGlobalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! Finite element
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data on the reference element
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points for the shape data
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetLocalFacetElemShapeData@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-15
! summary:  Get the shape data at the two end points of the element
!
! Computes the shape data on the reference element. It evaluates the
! data at the two end points. These end points are the facets of a
! line element.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetLocalFacetElemShapeData_test_1.F90)
!
! See also: [[obj_GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalFacetElemShapeData(obj, elemsd)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! Finite element
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data at the two end points
  END SUBROUTINE obj_GetLocalFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetGlobalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-15
! summary:  Get the shape data on the physical element
!
! Converts the local shape data in `elemsd` to shape data on the
! physical element. It uses the nodal coordinates `xij` and the
! geometry shape functions in `geoelemsd`.
!
! @note
! Call [[obj_GetLocalElemShapeData]] for `elemsd` and `geoelemsd`
! first. Both must use the same quadrature points.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetGlobalElemShapeData_test_1.F90)
!
! See also: [[obj_GetGlobalElemShapeData2]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData(obj, elemsd, xij, geoelemsd)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! Finite element
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data. On input it holds the local data. On output it
    !! holds the data on the physical element.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the element.
    !! The number of rows is at least the spatial dimension.
    !! The number of columns is at least the number of nodes of the
    !! geometry element in `geoelemsd`.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry.
    !! The routine reads it and does not change it.
  END SUBROUTINE obj_GetGlobalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetGlobalElemShapeData2@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-15
! summary:  Get the shape data on the physical element in one call
!
! Builds the shape data of the element and of its geometry. Then it
! converts them to shape data on the physical element.
!
! 1. It gets the quadrature points, unless `doNotInitQuad` is true.
! 2. It computes the geometry shape data in `geoelemsd` with order 1.
! 3. It computes the local shape data in `elemsd` with the order of
!    the element.
! 4. It converts `elemsd` to the physical element using `xij`.
!
! @note
! The order of the element is the same after the call.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetGlobalElemShapeData2_test_1.F90)
!
! See also: [[obj_GetGlobalElemShapeData]],
! [[obj_GetGlobalTimeElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalElemShapeData2( &
    obj, elemsd, xij, geoelemsd, quad, doNotInitQuad)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! Finite element
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data on the physical element
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the element.
    !! The number of rows is at least the spatial dimension.
    !! The number of columns is at least the number of nodes of the
    !! geometry element.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry.
    !! The routine builds it.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points.
    !! The routine builds them, unless `doNotInitQuad` is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: doNotInitQuad
    !! If true, the routine uses the given `quad` and does not build it.
    !! Default is false.
  END SUBROUTINE obj_GetGlobalElemShapeData2
END INTERFACE

!----------------------------------------------------------------------------
!                                       GetGlobalTimeElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-15
! summary:  Get the shape data of a time element
!
! Builds the shape data of a one-dimensional time element. The element
! lies between two times. The routine converts the local shape data to
! shape data on that time interval.
!
! 1. It gets the quadrature points, unless `doNotInitQuad` is true.
! 2. It computes the geometry shape data in `geoelemsd` with order 1.
! 3. It computes the local shape data in `elemsd` with the order of
!    the element.
! 4. It converts `elemsd` to the time interval `times(1:2)`.
!
! @note
! The order of the element is the same after the call.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetGlobalTimeElemShapeData_test_1.F90)
!
! See also: [[obj_GetGlobalTimeFacetElemShapeData]],
! [[obj_GetGlobalElemShapeData2]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalTimeElemShapeData( &
    obj, elemsd, times, geoelemsd, quad, doNotInitQuad)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! Finite element
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data on the time element
    REAL(DFP), INTENT(IN) :: times(:)
    !! Start and end time of the element.
    !! The routine uses `times(1:2)`.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry.
    !! The routine builds it.
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points.
    !! The routine builds them, unless `doNotInitQuad` is true.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: doNotInitQuad
    !! If true, the routine uses the given `quad` and does not build it.
    !! Default is false.
  END SUBROUTINE obj_GetGlobalTimeElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                       GetGlobalTimeElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-15
! summary:  Get the shape data at the two end times of a time element
!
! Builds the shape data of a time element at its two end points.
! These end points are the facets of the element.
!
! 1. It uses the end points of the reference element as quadrature
!    points.
! 2. It computes the geometry shape data in `geoelemsd` with order 1.
! 3. It computes the local shape data in `elemsd` with the order of
!    the element.
! 4. It converts `elemsd` to the time interval `times(1:2)`.
!
! @note
! The order of the element is the same after the call.
! @endnote
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetGlobalTimeFacetElemShapeData_test_1.F90)
!
! See also: [[obj_GetGlobalTimeElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalTimeFacetElemShapeData( &
    obj, elemsd, times, geoelemsd)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! Finite element
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data at the two end times
    REAL(DFP), INTENT(IN) :: times(:)
    !! Start and end time of the element.
    !! The routine uses `times(1:2)`.
    TYPE(ElemShapeData_), INTENT(INOUT) :: geoelemsd
    !! Local shape data of the geometry.
    !! The routine builds it.
  END SUBROUTINE obj_GetGlobalTimeFacetElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetLocalShapeIntegral_@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-21
! summary: Integral of the shape functions on the reference element
!
! For each point `xi(i)` of the reference element `[-1, 1]` the routine
! computes the integral of every shape function from `-1` to `xi(i)`:
!
! `ans(j, i) = INT_{-1}^{xi(i)} N_j(eta) d eta`
!
! It maps the quadrature points of the element (see
! [[obj_GetQuadraturePoints]]) from `[-1, 1]` to `[-1, xi(i)]`. The result
! is exact when the quadrature order is at least the order of the
! element. The integral is 0 at `xi = -1`.
!
! The routine works for every child class, because it only calls
! [[obj_GetQuadraturePoints]] and [[obj_GetLocalElemShapeData]]. It does
! not allocate `ans` and uses no allocatable work array.
!
! In a debug build it checks that the element is initiated, that `xi`
! is in `[-1, 1]` and that `ans` is large enough.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetLocalShapeIntegral_test_1.F90)
!
! See also: [[obj_GetGlobalShapeIntegral_]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalShapeIntegral_(obj, xi, ans, nrow, ncol)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! Finite element
    REAL(DFP), INTENT(IN) :: xi(:)
    !! Points of the reference element, in `[-1, 1]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! `ans(j, i)` is the integral of shape function `j` from `-1` to
    !! `xi(i)`; the routine writes `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of shape functions
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of points, `SIZE(xi)`
  END SUBROUTINE obj_GetLocalShapeIntegral_
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetGlobalShapeIntegral_@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-21
! summary: Integral of the shape functions on the physical element
!
! For each point `x(i)` of the element with the vertices `xij(1, 1)` and
! `xij(1, 2)` the routine computes the integral of every shape function
! from `xij(1, 1)` to `x(i)`:
!
! `ans(j, i) = INT_{xij(1, 1)}^{x(i)} N_j(s) ds`
!
! It maps each point to the reference element, integrates there as
! [[obj_GetLocalShapeIntegral_]] does, and multiplies by the Jacobian
! `(xij(1, 2) - xij(1, 1)) / 2`.
!
! If `isMapped` is true, `x` already holds the points mapped to the
! reference element `[-1, 1]`, and `xij` only gives the Jacobian. The
! default is false: `x` holds points of the physical element. In both
! cases the routine does not allocate `ans` and uses no allocatable
! work array.
!
! The routine also serves a time element: `x` are times and `xij` holds
! the start and the end time, for example the `coord` of the facet shape
! data from [[obj_GetGlobalTimeFacetElemShapeData]].
!
! In a debug build it checks that the element is initiated and has a
! nonzero length, that the points lie in the element and that `ans` is
! large enough.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetGlobalShapeIntegral_test_1.F90)
!
! See also: [[obj_GetLocalShapeIntegral_]]

INTERFACE
  MODULE SUBROUTINE obj_GetGlobalShapeIntegral_(obj, x, xij, ans, nrow, &
                                                ncol, isMapped)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! Finite element
    REAL(DFP), INTENT(IN) :: x(:)
    !! Points of the physical element, or of the reference element if
    !! `isMapped` is true
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Nodal coordinates of the element; the routine uses the vertices
    !! `xij(1, 1)` and `xij(1, 2)`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! `ans(j, i)` is the integral of shape function `j` from `xij(1, 1)`
    !! to `x(i)`; the routine writes `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! Number of shape functions
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! Number of points, `SIZE(x)`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isMapped
    !! If true, `x` is already mapped to `[-1, 1]`; default false
  END SUBROUTINE obj_GetGlobalShapeIntegral_
END INTERFACE

!----------------------------------------------------------------------------
!                                     GetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-19
! summary: Get the quadrature points for the finite element
!
! Returns the quadrature points that follow from the quadrature
! options of the element.
!
! Changes:
!   - 2026-12-17: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetQuadraturePoints_test_1.F90)
!
! See also: [[obj_GetQuadratureOrder]], [[obj_GetTotalQuadraturePoints]]

INTERFACE
  MODULE SUBROUTINE obj_GetQuadraturePoints(obj, quad)
    CLASS(AbstractOneDimFE_), INTENT(IN) :: obj
    !! Finite element
    TYPE(QuadraturePoint_), INTENT(INOUT) :: quad
    !! Quadrature points
  END SUBROUTINE obj_GetQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                       GetQuadratureOrder@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-19
! summary: Get the quadrature order for the finite element
!
! Returns the order of the quadrature rule of the element.
!
! Changes:
!   - 2026-12-17: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetQuadratureOrder_test_1.F90)
!
! See also: [[obj_GetQuadraturePoints]], [[obj_SetQuadratureOrder]]

INTERFACE
  MODULE FUNCTION obj_GetQuadratureOrder(obj) RESULT(ans)
    CLASS(AbstractOneDimFE_), INTENT(IN) :: obj
    !! Finite element
    INTEGER(I4B) :: ans
    !! Order of the quadrature rule
  END FUNCTION obj_GetQuadratureOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                     GetQuadraturePoints@QuadratureMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-05-14
! summary:  Get the interpolation points of a Lagrange element
!
! Copies the interpolation points of the element into `xij`.
! Each column holds one point.
! The vertices come first, then the internal points.
!
! @note
! Call a routine that builds the local shape data first, for example
! [[obj_GetLocalElemShapeData]]. Before that call, the element holds
! no points.
! @endnote
!
! Changes:
!   - 2026-12-17: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetInterpolationPoints_test_1.F90)
!
! See also: [[obj_GetLocalElemShapeData]]

INTERFACE
  MODULE SUBROUTINE obj_GetInterpolationPoints(obj, xij, nrow, ncol)
    CLASS(AbstractOneDimFE_), INTENT(IN) :: obj
    !! Finite element
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Interpolation points.
    !! It must hold at least `nrow` rows and `ncol` columns.
    INTEGER(I4B), INTENT(INOUT) :: nrow, ncol
    !! Number of rows and columns written to `xij`
  END SUBROUTINE obj_GetInterpolationPoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetBaseInterpolation
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-21
! summary:  Get the interpolation family of the basis functions
!
! Returns the four-letter interpolation code of the element.
! For example, `"LAGR"` stands for Lagrange.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetBaseInterpolation_test_1.F90)
!
! See also: [[obj_GetBaseContinuity]]

INTERFACE
  MODULE FUNCTION obj_GetBaseInterpolation(obj) RESULT(ans)
    CLASS(AbstractOneDimFE_), INTENT(in) :: obj
    !! Finite element
    CHARACTER(4) :: ans
    !! Interpolation code in upper case
  END FUNCTION obj_GetBaseInterpolation
END INTERFACE

!----------------------------------------------------------------------------
!                                               GetBaseContinuity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-21
! summary:  Get the continuity of the basis functions
!
! Returns the two-letter continuity code of the element.
! The code is one of `"H1"`, `"HC"`, `"HD"` or `"DG"`, in upper case.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetBaseContinuity_test_1.F90)
!
! See also: [[obj_GetBaseInterpolation]]

INTERFACE
  MODULE FUNCTION obj_GetBaseContinuity(obj) RESULT(ans)
    CLASS(AbstractOneDimFE_), INTENT(in) :: obj
    !! Finite element
    CHARACTER(2) :: ans
    !! Continuity code in upper case
  END FUNCTION obj_GetBaseContinuity
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-24
! summary:  Get the order of the finite element
!
! Returns the order of the basis functions of the element.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetOrder_test_1.F90)
!
! See also: [[obj_SetOrder]]

INTERFACE
  MODULE FUNCTION obj_GetOrder(obj) RESULT(ans)
    CLASS(AbstractOneDimFE_), INTENT(IN) :: obj
    !! Finite element
    INTEGER(I4B) :: ans
    !! Order of the basis functions
  END FUNCTION obj_GetOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetTotalQuadraturePoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-21
! summary: Get total number of quadrature points
!
! Returns the number of points of the quadrature rule of the element.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/GetTotalQuadraturePoints_test_1.F90)
!
! See also: [[obj_GetQuadraturePoints]], [[obj_GetQuadratureOrder]]

INTERFACE
  MODULE FUNCTION obj_GetTotalQuadraturePoints(obj) RESULT(ans)
    CLASS(AbstractOneDimFE_), INTENT(IN) :: obj
    !! Finite element
    INTEGER(I4B) :: ans
    !! Number of quadrature points
  END FUNCTION obj_GetTotalQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate the element from a toml table
!
! Initiates `obj` with the options read from `table`.
! It first removes any earlier content of `obj`.
! The keys are the keys of `OneDimBasisOpt_`.
!
! Examples
!
! - [test 1](|classes|AbstractOneDimFE/examples/ImportFromToml_test_1.F90)
!   reads the table `fe` of `ImportFromToml_test_1.toml`
!
! See also: [[obj_ImportFromToml2]], [[OneDimBasisOpt_]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! Finite element
    TYPE(toml_table), INTENT(INOUT) :: table
    !! Toml table that holds the keys
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiate the element from a toml file
!
! Reads the toml file, finds the table named `tomlName` and initiates
! `obj` from it.
! Give the file as `afile` or as `filename`.
! The keys are the same as for [[obj_ImportFromToml1]].
!
! @note
! In debug builds the routine raises an error when the table is
! missing. Release builds do not check.
! @endnote
!
! Examples
!
! - [test 2](|classes|AbstractOneDimFE/examples/ImportFromToml_test_2.F90)
!   reads the table `fe` of `ImportFromToml_test_1.toml`
!
! See also: [[obj_ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, &
                                        filename, printToml)
    CLASS(AbstractOneDimFE_), INTENT(INOUT) :: obj
    !! Finite element
    CHARACTER(*), INTENT(IN) :: tomlName
    !! Name of the table to read
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! Open toml file
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! Name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! Not used by this routine
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractOneDimFE_Class
