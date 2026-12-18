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

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: OneDimLagrangeFE public interfaces
!
! Defines the finite element type, its pointer wrapper and the procedures
! declared in this module. Implementations reside in the corresponding
! submodule.
!
MODULE OneDimLagrangeFE_Class
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapedata_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE
PRIVATE

PUBLIC :: OneDimLagrangeFE_
PUBLIC :: OneDimLagrangeFEPointer_
PUBLIC :: OneDimLagrangeFEPointer
PUBLIC :: OneDimLagrangeFE
PUBLIC :: FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                          OneDimLagrangeFE_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: One-dimensional Lagrange finite element
!
! `OneDimLagrangeFE_` is the Lagrange finite element on a line cell.
! It extends `AbstractOneDimFE_` and adds no data components.
! The initialization state and the basis options come from the parent.
!
! The type overrides the shape data evaluation and the sampling of
! nodal DOF values.
!
! The pointer constructors `OneDimLagrangeFEPointer` give the caller
! ownership of the new object.
! Call the `DEALLOCATE` binding to reset such an object.
! Then use the intrinsic `DEALLOCATE` to free it.
!
! Examples
!
! - [test 1](|classes|OneDimLagrangeFE/examples/OneDimLagrangeFE_EmptyConstructor_test_1.F90)
!   empty pointer constructor
! - [test 2](|classes|OneDimLagrangeFE/examples/OneDimLagrangeFE_Constructor_test_1.F90)
!   configured pointer constructor
! - [test 3](|classes|OneDimLagrangeFE/examples/OneDimLagrangeFE_ValueConstructor_test_1.F90)
!   value constructor
!
! See also: [[AbstractOneDimFE_]]

TYPE, EXTENDS(AbstractOneDimFE_) :: OneDimLagrangeFE_
CONTAINS
  PRIVATE
  PROCEDURE, PUBLIC, PASS(obj) :: GetLocalElemShapeData => &
    obj_GetLocalElemShapeData
  !! Evaluates the shape data on the reference line for a quadrature rule.

  PROCEDURE, PASS(obj) :: GetTimeDOFValueFromSTFunction => &
    obj_GetTimeDOFValueFromSTFunction
  !! Samples nodal DOF values in time from a space-time function.
  PROCEDURE, PASS(obj) :: GetTimeDOFValueFromConstant => &
    obj_GetTimeDOFValueFromConstant
  !! Samples nodal DOF values in time for a constant.
  PROCEDURE, PUBLIC, PASS(obj) :: GetDOFValueFromTimeFunction => &
    obj_GetDOFValueFromTimeFunction
  !! Samples nodal DOF values from a function of time.
  PROCEDURE, PUBLIC, PASS(obj) :: GetDOFValueFromSpaceFunction => &
    obj_GetDOFValueFromSpaceFunction
  !! Samples nodal DOF values from a function of space.
  PROCEDURE, PUBLIC, PASS(obj) :: GetDOFValueFromConstant => &
    obj_GetDOFValueFromConstant
  !! Samples nodal DOF values for a constant.
END TYPE OneDimLagrangeFE_

!----------------------------------------------------------------------------
!                                                   OneDimLagrangeFEPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Pointer wrapper for `OneDimLagrangeFE_`
!
! The wrapper holds one pointer to a `OneDimLagrangeFE_` object.
! Use it to build arrays of pointers.
! The pointer is null by default.
!
! The wrapper does not own its target.
! Keep another reference to the target if you need to free it later.
!
! Examples
!
! - [test 1](|classes|OneDimLagrangeFE/examples/OneDimLagrangeFE_Deallocate_test_1.F90)
!   releases a vector of wrappers
!
! See also: [[OneDimLagrangeFE_]]

TYPE :: OneDimLagrangeFEPointer_
  CLASS(OneDimLagrangeFE_), POINTER :: ptr => NULL()
  !! Pointer to the finite element; null by default.
END TYPE OneDimLagrangeFEPointer_

!----------------------------------------------------------------------------
!                                          GetLocalElemShapeData@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-15
! summary: Evaluate reference cell shape data
!
! Evaluates the Lagrange shape functions on the reference line.
! The evaluation uses the quadrature points in `quad`.
! The result in `elemsd` holds the basis values, their reference
! derivatives and the quadrature weights.
!
! The mapping to the physical cell is a separate step.
!
! Examples
!
! - [test 1](|classes|OneDimLagrangeFE/examples/OneDimLagrangeFE_Shapes_test_1.F90)
!
! See also: [[AbstractOneDimFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetLocalElemShapeData(obj, elemsd, quad)
    CLASS(OneDimLagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object, already initiated.
    TYPE(ElemShapedata_), INTENT(INOUT) :: elemsd
    !! Shape data on the reference line, set on return.
    TYPE(QuadraturePoint_), INTENT(IN) :: quad
    !! Quadrature points on the reference line.
  END SUBROUTINE obj_GetLocalElemShapeData
END INTERFACE

!----------------------------------------------------------------------------
!                                            OneDimLagrangeFEPointer@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-12
! summary: Allocate an uninitialized finite element target
!
! Allocates a new `OneDimLagrangeFE_` object and returns a pointer to it.
! The object is not initiated.
! Call `Initiate` on it before use.
!
! The caller owns the object.
! Call its `DEALLOCATE` binding to reset it.
! Then use the intrinsic `DEALLOCATE` to free it.
!
! Returns:
!   ans : TYPE(OneDimLagrangeFE_) - pointer to the new object
!
! Examples
!
! - [test 1](|classes|OneDimLagrangeFE/examples/OneDimLagrangeFE_EmptyConstructor_test_1.F90)
!
! See also: [[OneDimLagrangeFEPointer]]

INTERFACE OneDimLagrangeFEPointer
  MODULE FUNCTION obj_OneDimLagrangeFEPointer1() RESULT(ans)
    TYPE(OneDimLagrangeFE_), POINTER :: ans
    !! Pointer to the new, uninitiated object.
  END FUNCTION obj_OneDimLagrangeFEPointer1
END INTERFACE OneDimLagrangeFEPointer

!----------------------------------------------------------------------------
!                                                   OneDimLagrangeFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Allocate and initialize a finite element target
!
! Allocates a new scalar Lagrange element and returns a pointer to it.
! The element is initiated with the given continuity, interpolation point
! type, polynomial basis type and order.
!
! The caller owns the element.
! Call its `DEALLOCATE` binding to reset it.
! Then use the intrinsic `DEALLOCATE` to free it.
!
! Returns:
!   ans : TYPE(OneDimLagrangeFE_) - pointer to the new, initiated element
!
! Examples
!
! - [test 1](|classes|OneDimLagrangeFE/examples/OneDimLagrangeFE_Constructor_test_1.F90)
!
! See also: [[OneDimLagrangeFE]]

INTERFACE OneDimLagrangeFEPointer
  MODULE FUNCTION obj_OneDimLagrangeFEPointer2( &
    baseContinuity, ipType, basisType, order, alpha, beta, lambda) &
    RESULT(ans)
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! Continuity of the basis, for example `"H1"`.
    INTEGER(I4B), INTENT(IN) :: ipType
    !! Interpolation point type; use the `TypeInterpolationOpt` constants.
    INTEGER(I4B), INTENT(IN) :: basisType
    !! Polynomial basis type; use the `TypePolynomialOpt` constants.
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order of the element.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter `alpha`, used by Jacobi-type bases.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter `beta`, used by Jacobi-type bases.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter `lambda`, used by ultraspherical bases.
    TYPE(OneDimLagrangeFE_), POINTER :: ans
    !! Pointer to the new, initiated element.
  END FUNCTION obj_OneDimLagrangeFEPointer2
END INTERFACE OneDimLagrangeFEPointer

!----------------------------------------------------------------------------
!                                                   OneDimLagrangeFE@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Construct a one-dimensional Lagrange value
!
! Returns a scalar Lagrange element as a value.
! The element is initiated with the given continuity, interpolation point
! type, polynomial basis type and order.
!
! Call the `DEALLOCATE` binding of the result when you finish with it.
!
! Returns:
!   ans : TYPE(OneDimLagrangeFE_) - the initiated element
!
! Examples
!
! - [test 1](|classes|OneDimLagrangeFE/examples/OneDimLagrangeFE_ValueConstructor_test_1.F90)
!
! See also: [[OneDimLagrangeFEPointer]]

INTERFACE OneDimLagrangeFE
  MODULE FUNCTION obj_OneDimLagrangeFE( &
    baseContinuity, ipType, basisType, order, alpha, beta, lambda) &
    RESULT(ans)
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! Continuity of the basis, for example `"H1"`.
    INTEGER(I4B), INTENT(IN) :: ipType
    !! Interpolation point type; use the `TypeInterpolationOpt` constants.
    INTEGER(I4B), INTENT(IN) :: basisType
    !! Polynomial basis type; use the `TypePolynomialOpt` constants.
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order of the element.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter `alpha`, used by Jacobi-type bases.
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter `beta`, used by Jacobi-type bases.
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter `lambda`, used by ultraspherical bases.
    TYPE(OneDimLagrangeFE_) :: ans
    !! The initiated element.
  END FUNCTION obj_OneDimLagrangeFE
END INTERFACE OneDimLagrangeFE

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-24
! summary: Reset and deallocate a finite element value vector
!
! Resets every element of `obj` and then frees the array.
! It calls the `DEALLOCATE` binding of each element.
! If `obj` is not allocated, nothing happens.
!
! Examples
!
! - [test 1](|classes|OneDimLagrangeFE/examples/OneDimLagrangeFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Ptr_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Vector(obj)
    TYPE(OneDimLagrangeFE_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Vector of elements; it is not allocated on return.
  END SUBROUTINE Deallocate_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-09-09
! summary: Reset and detach a finite element pointer vector
!
! Resets the targets of a vector of pointer wrappers and frees the vector.
! For each wrapper whose `ptr` is associated, it calls the `DEALLOCATE`
! binding of the target and then nullifies `ptr`.
! If `obj` is not allocated, nothing happens.
!
! @note
! The targets themselves are not freed.
! Use the intrinsic `DEALLOCATE` on them if you own them.
! @endnote
!
! Examples
!
! - [test 1](|classes|OneDimLagrangeFE/examples/OneDimLagrangeFE_Deallocate_test_1.F90)
!
! See also: [[Deallocate_Vector]]

INTERFACE FiniteElementDeallocate
  MODULE SUBROUTINE Deallocate_Ptr_Vector(obj)
    TYPE(OneDimLagrangeFEPointer_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! Vector of pointer wrappers; it is not allocated on return.
  END SUBROUTINE Deallocate_Ptr_Vector
END INTERFACE FiniteElementDeallocate

!----------------------------------------------------------------------------
!                                                    GetTimeDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-02
! summary: DOF values of the constant one in time
!
! Returns the DOF values of the constant function one. Each returned
! value is `1.0`.
!
! If `onlyFaceBubble` is true, it returns only the interior DOFs. That
! gives `MAX(elemsd%nns - 2, 0)` values. Otherwise it returns
! `elemsd%nns` values. `tsize` is the number of values written to `ans`.
!
! Changes:
!   - 2026-12-17: `onlyFaceBubble` is false when you leave it out.
!
! Examples
!
! - [test 1](|classes|OneDimLagrangeFE/examples/GetDOFValueFromConstant_test_1.F90)
!
! See also: [[AbstractOneDimFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetTimeDOFValueFromConstant( &
    obj, elemsd, times, ans, tsize, massMat, ipiv, funcValue, &
    onlyFaceBubble, icompo)
    CLASS(OneDimLagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the element. `elemsd%nns` is the number of nodes.
    REAL(DFP), INTENT(IN) :: times(:)
    !! Not used.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values written to `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Not used.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Not used.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Not used.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyFaceBubble
    !! If true, return the interior DOFs alone. Default is false.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Not used.
  END SUBROUTINE obj_GetTimeDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetDOFValue@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-01
! summary: DOF values of a space-time function in time
!
! Returns the DOF values of a space-time function for the time direction
! of the element. The spatial point is fixed. Each DOF is the function
! value at the time of one interpolation point.
!
! The function `func` has `n` arguments. The last one is time. The first
! `n - 1` are space coordinates. The routine reads them from
! `x(1:n - 1)`.
!
! @note
! `n` must be between 1 and 4, and `x` must have at least `n - 1` entries.
! Only debug builds check this.
! @endnote
!
! An interpolation point with reference coordinate `xi` in `[-1, 1]` has
! the time `(1 - xi) / 2 * times(1) + (1 + xi) / 2 * times(2)`.
!
! If `onlyFaceBubble` is true, it skips the two end point DOFs. It then
! returns `MAX(elemsd%nns - 2, 0)` values. Otherwise it returns
! `elemsd%nns` values. `tsize` is the number of values written to `ans`.
!
! Changes:
!   - 2026-12-17: Debug builds check the number of arguments of `func` and
!     the size of `x`.
!
! Examples
!
! - [test 1](|classes|OneDimLagrangeFE/examples/GetTimeDOFValue_test_1.F90)
!
! See also: [[AbstractOneDimFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetTimeDOFValueFromSTFunction( &
    obj, elemsd, x, nsd, times, func, ans, tsize, massMat, ipiv, funcValue, &
    onlyFaceBubble, icompo)
    CLASS(OneDimLagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the element. `elemsd%nns` is the number of nodes.
    REAL(DFP), INTENT(IN) :: x(:)
    !! Fixed space point. It needs at least `n - 1` entries.
    INTEGER(I4B), INTENT(IN) :: nsd
    !! Not used.
    REAL(DFP), INTENT(IN) :: times(:)
    !! Time interval end points, `SIZE(times) = 2`.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar space-time function. Its last argument is time.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values written to `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Not used.
    INTEGER(I4B), INTENT(OUT) :: ipiv(:)
    !! Not used.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Not used.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only the interior DOFs.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Not used.
  END SUBROUTINE obj_GetTimeDOFValueFromSTFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetDOFValue@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-02
! summary: DOF values of the constant one
!
! Returns the DOF values of the constant function one. Each returned
! value is `1.0`.
!
! If `onlyFaceBubble` is true, it returns only the interior DOFs. That
! gives `MAX(elemsd%nns - 2, 0)` values. Otherwise it returns
! `elemsd%nns` values. `tsize` is the number of values written to `ans`.
!
! Changes:
!   - 2026-12-17: `onlyFaceBubble` is false when you leave it out.
!
! Examples
!
! - [test 1](|classes|OneDimLagrangeFE/examples/GetDOFValueFromConstant_test_1.F90)
!
! See also: [[AbstractOneDimFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetDOFValueFromConstant( &
    obj, elemsd, times, ans, tsize, massMat, ipiv, funcValue, &
    onlyFaceBubble, icompo)
    CLASS(OneDimLagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the element. `elemsd%nns` is the number of nodes.
    REAL(DFP), INTENT(IN) :: times(:)
    !! Not used.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values written to `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Not used.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! Not used.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Not used.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: onlyFaceBubble
    !! If true, return the interior DOFs alone. Default is false.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: icompo
    !! Not used.
  END SUBROUTINE obj_GetDOFValueFromConstant
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetDOFValue@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-01
! summary: DOF values of a function of space
!
! Returns the DOF values of a scalar function of one space variable.
! Each DOF is the function value at one interpolation point.
!
! An interpolation point with reference coordinate `xi` in `[-1, 1]` has
! the position `(1 - xi) / 2 * x(1) + (1 + xi) / 2 * x(2)`. The function
! `func` takes this position as its only argument.
!
! If `onlyFaceBubble` is true, it skips the two end point DOFs. It then
! returns `MAX(elemsd%nns - 2, 0)` values. Otherwise it returns
! `elemsd%nns` values. `tsize` is the number of values written to `ans`.
!
! Examples
!
! - [test 1](|classes|OneDimLagrangeFE/examples/GetDOFValueFromSpaceFunction_test_1.F90)
!
! See also: [[AbstractOneDimFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetDOFValueFromSpaceFunction( &
    obj, elemsd, x, func, ans, tsize, massMat, ipiv, funcValue, &
    onlyFaceBubble)
    CLASS(OneDimLagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the element. `elemsd%nns` is the number of nodes.
    REAL(DFP), INTENT(IN) :: x(:)
    !! End points of the interval in space, `SIZE(x) = 2`.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar function of one argument.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values written to `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Not used.
    INTEGER(I4B), INTENT(OUT) :: ipiv(:)
    !! Not used.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Not used.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only the interior DOFs.
  END SUBROUTINE obj_GetDOFValueFromSpaceFunction
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetDOFValueFromTimeFunction@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-01
! summary: DOF values of a function of time
!
! Returns the DOF values of a scalar function of time. Each DOF is the
! function value at the time of one interpolation point.
!
! An interpolation point with reference coordinate `xi` in `[-1, 1]` has
! the time `(1 - xi) / 2 * times(1) + (1 + xi) / 2 * times(2)`. The
! function `func` takes this time as its only argument.
!
! If `onlyFaceBubble` is true, it skips the two end point DOFs. It then
! returns `MAX(elemsd%nns - 2, 0)` values. Otherwise it returns
! `elemsd%nns` values. `tsize` is the number of values written to `ans`.
!
! Examples
!
! - [test 1](|classes|OneDimLagrangeFE/examples/GetDOFValueFromTimeFunction_test_1.F90)
!
! See also: [[AbstractOneDimFE_]]

INTERFACE
  MODULE SUBROUTINE obj_GetDOFValueFromTimeFunction( &
    obj, elemsd, times, func, ans, tsize, massMat, ipiv, &
    funcValue, onlyFaceBubble)
    CLASS(OneDimLagrangeFE_), INTENT(INOUT) :: obj
    !! Finite element object of the declared class.
    TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd
    !! Shape data of the element. `elemsd%nns` is the number of nodes.
    REAL(DFP), INTENT(IN) :: times(:)
    !! Time interval end points, `SIZE(times) = 2`.
    TYPE(UserFunction_), INTENT(INOUT) :: func
    !! Scalar function of one argument.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values. The first `tsize` entries are set.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of values written to `ans`.
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! Not used.
    INTEGER(I4B), INTENT(OUT) :: ipiv(:)
    !! Not used.
    REAL(DFP), INTENT(INOUT) :: funcValue(:)
    !! Not used.
    LOGICAL(LGT), INTENT(IN) :: onlyFaceBubble
    !! If true, return only the interior DOFs.
  END SUBROUTINE obj_GetDOFValueFromTimeFunction
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE OneDimLagrangeFE_Class
