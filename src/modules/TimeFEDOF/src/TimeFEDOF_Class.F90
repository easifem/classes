! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
! Vikas Sharma, Ph.D., vickysharma0812@gmail.com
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

MODULE TimeFEDOF_Class
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_

IMPLICIT NONE
PRIVATE

PUBLIC :: TimeFEDOF_
PUBLIC :: TimeFEDOFPointer_

!----------------------------------------------------------------------------
!                                                              TimeFEDOF_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Degrees of freedom (DOF) of a finite element in time
!
! `TimeFEDOF_` describes a one-dimensional finite element in time.
! It stores the polynomial order, the total number of DOF, the base
! continuity and the base interpolation.
! It also holds a pointer `fe` to the one-dimensional element.
! Call `Initiate` or `ImportFromToml` before any other method.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/Initiate_test_1.F90)
! - [test 2](|classes|TimeFEDOF/examples/Initiate_test_2.F90)
!
! See also: [[TimeFEDOF_:Initiate]]

TYPE :: TimeFEDOF_
  PRIVATE
  LOGICAL(LGT) :: isinit = .FALSE.
  !! `.TRUE.` after `Initiate` or `ImportFromToml`
  LOGICAL(LGT) :: isLagr = .FALSE.
  !! `.TRUE.` when `baseInterpolation` is `"LAGR"`
  LOGICAL(LGT) :: isMaxConSet = .FALSE.
  !! `.TRUE.` once `GetMaxTotalConnectivity` has stored `maxCon`
  LOGICAL(LGT) :: isMaxQuadPointSet = .FALSE.
  !! `.TRUE.` once `GetMaxTotalQuadraturePoints` has stored
  !! `maxQuadPoint`
  INTEGER(I4B) :: tdof = 0
  !! Total number of degrees of freedom
  INTEGER(I4B) :: maxCon = 0
  !! maximum number of connectivity
  INTEGER(I4B) :: maxQuadPoint = 0
  !! maximum number of quadrature points
  CHARACTER(2) :: baseContinuity = "H1"
  !! continuity of the basis on the reference element.
  !! The value is `"H1"` or `"DG"`.
  CHARACTER(4) :: baseInterpolation = "LAGR"
  !! basis functions for interpolation on the reference element.
  !! The value is one of these:
  !! `"LAGR"` for Lagrange,
  !! `"HIER"` for hierarchical,
  !! `"ORTH"` for orthogonal.
  INTEGER(INT8) :: scaleForQuadOrder = 2_INT8
  !! Scale for the quadrature order.
  !! Quadrature order = element order * `scaleForQuadOrder`.
  !! The quadrature points use this order.
  INTEGER(INT8) :: cellOrder = 0
  !! Order of time element
  CLASS(AbstractOneDimFE_), POINTER :: fe => NULL()
  !! pointer to the one-dimensional finite element. The object owns it.

CONTAINS
  !CONSTRUCTOR:
  !@ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate the object
  PROCEDURE, PUBLIC, PASS(obj) :: Copy => obj_Copy
  !! Copy
  GENERIC, PUBLIC :: ASSIGNMENT(=) => Copy
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the data
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! Returns true after initiation

  !IO:
  !@IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the contents of TimeFEDOF
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import from toml
  PROCEDURE, PRIVATE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import from toml
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! Import from toml file

  !GET:
  !@GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: GetCaseName => obj_GetCaseName
  !! Get the case name, `baseContinuity` joined with
  !! `baseInterpolation`
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalDOF => obj_GetTotalDOF
  !! Retuns the total degrees of freedom in TimeFEDOF
  PROCEDURE, PUBLIC, PASS(obj) :: GetBaseInterpolation => &
    obj_GetBaseInterpolation
  !! Get the base interpolation
  PROCEDURE, PUBLIC, PASS(obj) :: IsLagrange => obj_IsLagrange
  !! True when the base interpolation is Lagrange
  PROCEDURE, PUBLIC, PASS(obj) :: GetBaseContinuity => obj_GetBaseContinuity
  !! Get the base continuity
  PROCEDURE, PUBLIC, PASS(obj) :: GetCellOrder => obj_GetCellOrder
  !! Get the cell order
  PROCEDURE, PUBLIC, PASS(obj) :: GetFEPointer => obj_GetFEPointer
  !! Get FE pointer
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxTotalConnectivity => &
    obj_GetMaxTotalConnectivity
  !! Get maximum total connectivity
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxTotalQuadraturePoints => &
    obj_GetMaxTotalQuadraturePoints
  !! Get the maximum total quadrature points
  PROCEDURE, PUBLIC, PASS(obj) :: GetTimeWeights => obj_GetTimeWeights
  !! Get the sample times and weights that give the time DOFs of a function

  !SET:
  !@SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetFE => obj_SetFE
  !! Set FE object
END TYPE TimeFEDOF_

!----------------------------------------------------------------------------
!                                                          TimeFEDOFPointer_
!----------------------------------------------------------------------------

TYPE :: TimeFEDOFPointer_
  TYPE(TimeFEDOF_), POINTER :: ptr => NULL()
END TYPE TimeFEDOFPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-14
! summary: Initiate an instance of `TimeFEDOF_`
!
! Sets up the time finite element and the degrees of freedom (DOF).
! The element has the polynomial degree `order`, so it has `order + 1`
! DOF.
!
! It first deallocates any earlier content of `obj`.
! It keeps the first two characters of `baseContinuity` and the first
! four of `baseInterpolation`, in upper case.
! It hands the options for the element and its quadrature rule to the
! one-dimensional finite element of `obj`.
!
! @note
! `baseContinuity` needs two letters or more, and `baseInterpolation` four
! or more. When `baseInterpolation` is `"LAGR"`, `ipType` must be present.
! Debug builds check this.
! @endnote
!
! @note
! The quadrature order is always `order * scaleForQuadOrder`. `SetFE` and
! `GetMaxTotalQuadraturePoints` set it on the element. So
! `quadratureOrder`, `quadratureIsOrder`, `quadratureNips` and
! `quadratureIsNips` have no effect.
! @endnote
!
! Changes:
!   - 2026-12-21: Check the length of the two names in debug builds.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/Initiate_test_1.F90)
! - [test 2](|classes|TimeFEDOF/examples/Initiate_test_2.F90)
!
! See also: [[TimeFEDOF_:ImportFromToml]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate( &
    obj, order, baseContinuity, baseInterpolation, feType, ipType, &
    basisType, alpha, beta, lambda, dofType, transformType, &
    quadratureType, quadratureOrder, quadratureIsOrder, quadratureNips, &
    quadratureIsNips, quadratureAlpha, quadratureBeta, quadratureLambda, &
    scaleForQuadOrder)
    CLASS(TimeFEDOF_), INTENT(INOUT) :: obj
    !! the object to initiate
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order of the time element
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis, `"H1"` or `"DG"`
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis used for interpolation, for example `"Lagrange"`,
    !! `"Hierarchical"` or `"Orthogonal"`; `obj` keeps the first four
    !! letters in upper case
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: fetype
    !! Finite element type
    !! Default is Scalar, (Vector)
    !! Read docs of AbstractOneDimFE
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ipType
    !! interpolation type
    !! Read docs of AbstractOneDimFE
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! type of basis function for constructing the Lagrange polynomial.
    !! Relevant when `baseInterpolation` is `"LAGR"`.
    !! Read docs of AbstractOneDimFE
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! alpha parameter for jacobian polynomial
    !! Read docs of AbstractOneDimFE
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! beta parameter for jacobian polynomial
    !! Read docs of AbstractOneDimFE
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! lambda parameter for Ultraspherical parameter
    !! relevant when `baseInterpolation` is `"LAGR"`
    !! and `basisType` is Ultraspherical
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dofType
    !! Degree of freedom type, default is nodal
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: transformType
    !! transformation type, from reference element to physical element
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureType
    !! Quadrature type
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureOrder
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsOrder
    !! no effect, as `quadratureOrder`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: quadratureNips
    !! no effect: `scaleForQuadOrder` decides the quadrature order
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: quadratureIsNips
    !! no effect, as `quadratureNips`
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureAlpha
    !! Jacobi parameter for quadrature
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureBeta
    !! Jacobi parameter for quadrature
    REAL(DFP), OPTIONAL, INTENT(IN) :: quadratureLambda
    !! Ultraspherical parameter for quadrature
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scaleForQuadOrder
    !! Scale for the quadrature order; `obj` keeps it.
    !! Default is 2.
    !! The quadrature order is then `order * scaleForQuadOrder`.
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                    Copy@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-23
! summary: Copies `obj2` into `obj`
!
! Copies all components of `obj2` into `obj`.
! The assignment `obj = obj2` calls this method.
!
! The copy has its own element `fe`, a copy of the element of `obj2`. So
! the two objects are independent. The routine first frees the old element
! of `obj`.
!
! Changes:
!   - 2026-12-21: Copy the element instead of the pointer to it.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/Copy_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Copy(obj, obj2)
    CLASS(TimeFEDOF_), INTENT(INOUT) :: obj
    !! the object that receives the copy
    CLASS(TimeFEDOF_), INTENT(IN) :: obj2
    !! the object to copy
  END SUBROUTINE obj_Copy
END INTERFACE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-20
! summary: Deallocates the data and resets `obj` to its default state
!
! Resets every component to its default value.
! It also frees the element `fe`. A pointer from `GetFEPointer` is not
! valid any more.
! Afterwards `IsInitiated` returns `.FALSE.`.
!
! Changes:
!   - 2026-12-21: Free the element `fe`.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/Deallocate_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(TimeFEDOF_), INTENT(INOUT) :: obj
    !! the object to deallocate
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                              IsInitiated@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-14
! summary: Returns true after initiation of the `TimeFEDOF_`
!
! Returns `.TRUE.` after `Initiate` or `ImportFromToml`.
! Returns `.FALSE.` for a new object and after `Deallocate`.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/Initiate_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(TimeFEDOF_), INTENT(IN) :: obj
    !! the object to test
    LOGICAL(LGT) :: ans
    !! `.TRUE.` after initiation of `obj`
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-19
! summary: Displays the content of `TimeFEDOF_`
!
! Prints `msg`, then the value of `isInit`.
! If `isInit` is false, it prints nothing more.
! Otherwise it prints all components and the element `fe`, if any.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(TimeFEDOF_), INTENT(IN) :: obj
    !! the object to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message to print before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output file; default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiates `obj` from a toml table
!
! Reads the settings from `table` and initiates `obj`.
! It first deallocates any earlier content of `obj`.
!
! The table can hold these keys:
!
! - `order`: polynomial order of the time element; default is 0.
! - `scaleForQuadOrder`: scale for the quadrature order; default is 2.
!   The keys `order` and `nips` of the quadrature table have no effect.
!
! The same table holds the element type and its settings.
! The base continuity and the base interpolation come from the element.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/ImportFromToml_test_1.F90)
!
! See also: [[TimeFEDOF_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(TimeFEDOF_), INTENT(INOUT) :: obj
    !! the object to initiate
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table with the settings
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiates `obj` from a table of a toml file
!
! Reads the toml file, finds the table named `tomlName`, and initiates
! `obj` from it.
! Give the file either as `afile` or as `filename`.
!
! @note
! If the table `tomlName` is missing, debug builds stop with an error.
! @endnote
!
! Changes:
!   - 2026-12-21: Print the table when `printToml` is true.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/ImportFromToml_test_1.F90)
!
! See also: [[TimeFEDOF_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, &
                                        filename, printToml)
    CLASS(TimeFEDOF_), INTENT(INOUT) :: obj
    !! the object to initiate
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table that holds the settings
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! the toml file, already open
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, prints the table `tomlName`; default is false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetCaseName@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-07-27
! summary:  Returns the case name of `TimeFEDOF_`
!
! The case name joins `baseContinuity` and `baseInterpolation`.
! For example, it is `"H1LAGR"`.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/Initiate_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetCaseName(obj) RESULT(ans)
    CLASS(TimeFEDOF_), INTENT(IN) :: obj
    !! the object to query
    CHARACTER(6) :: ans
    !! the case name, six characters
  END FUNCTION obj_GetCaseName
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetTotalDOF@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-21
! summary: Returns the total number of DOF in `TimeFEDOF_`
!
! The total is `order + 1`, where `order` is the order of the time
! element.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/Initiate_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetTotalDOF(obj) RESULT(ans)
    CLASS(TimeFEDOF_), INTENT(IN) :: obj
    !! the object to query
    INTEGER(I4B) :: ans
    !! total number of degrees of freedom
  END FUNCTION obj_GetTotalDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetBaseInterpolation@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-24
! summary: Returns the base interpolation
!
! The result is `"LAGR"`, `"HIER"` or `"ORTH"`, in upper case.
! The default is `"LAGR"`.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/Initiate_test_1.F90)
!
! See also: [[TimeFEDOF_:IsLagrange]]

INTERFACE
  MODULE FUNCTION obj_GetBaseInterpolation(obj) RESULT(ans)
    CLASS(TimeFEDOF_), INTENT(IN) :: obj
    !! the object to query
    CHARACTER(4) :: ans
    !! the base interpolation
  END FUNCTION obj_GetBaseInterpolation
END INTERFACE

!----------------------------------------------------------------------------
!                                                      IsLagrange@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-15
! summary: Returns true when the base interpolation in time is Lagrange
!
! Returns `.TRUE.` when `baseInterpolation` is `"LAGR"`.
! In that case the time DOFs are the values at the interpolation points.
! `Initiate` and `ImportFromToml` store this flag.
! Before initiation it is `.FALSE.`.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/Initiate_test_1.F90)
!
! See also: [[TimeFEDOF_:GetBaseInterpolation]]

INTERFACE
  MODULE FUNCTION obj_IsLagrange(obj) RESULT(ans)
    CLASS(TimeFEDOF_), INTENT(IN) :: obj
    !! the object to query
    LOGICAL(LGT) :: ans
    !! `.TRUE.` when the base interpolation is Lagrange
  END FUNCTION obj_IsLagrange
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetBaseContinuity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-24
! summary: Returns the base continuity
!
! The result is `"H1"` or `"DG"`, in upper case.
! The default is `"H1"`.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/Initiate_test_1.F90)
!
! See also: [[TimeFEDOF_:GetBaseInterpolation]]

INTERFACE
  MODULE FUNCTION obj_GetBaseContinuity(obj) RESULT(ans)
    CLASS(TimeFEDOF_), INTENT(IN) :: obj
    !! the object to query
    CHARACTER(2) :: ans
    !! the base continuity
  END FUNCTION obj_GetBaseContinuity
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetCellOrder@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-17
! summary: Returns the polynomial order of the time element
!
! This is the `order` given to `Initiate`.
! It is 0 before initiation.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/Initiate_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetCellOrder(obj) RESULT(ans)
    CLASS(TimeFEDOF_), INTENT(IN) :: obj
    !! the object to query
    INTEGER(I4B) :: ans
    !! the order of the time element
  END FUNCTION obj_GetCellOrder
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetFEPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-20
! summary: Returns a pointer to the time finite element
!
! The result points to the element `fe` stored in `obj`.
! It does not copy the element.
! The pointer is null when `obj` has no element.
!
! @warning
! Do not deallocate the element through this pointer.
! `obj` owns the element.
! @endwarning
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/Initiate_test_1.F90)
!
! See also: [[TimeFEDOF_:SetFE]]

INTERFACE
  MODULE FUNCTION obj_GetFEPointer(obj) RESULT(ans)
    CLASS(TimeFEDOF_), INTENT(IN) :: obj
    !! the object to query
    CLASS(AbstractOneDimFE_), POINTER :: ans
    !! pointer to the time element
  END FUNCTION obj_GetFEPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                          GetMaxTotalConnectivity@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-21
! summary: Returns the maximum total connectivity
!
! Returns the largest number of DOF on one element.
! A time element is one-dimensional, so this equals the total number of
! DOF, `order + 1`.
! The first call stores the value in `obj`.
! Later calls return the stored value.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/GetMaxTotalConnectivity_test_1.F90)
!
! See also: [[TimeFEDOF_:GetTotalDOF]]

INTERFACE
  MODULE FUNCTION obj_GetMaxTotalConnectivity(obj) RESULT(ans)
    CLASS(TimeFEDOF_), INTENT(INOUT) :: obj
    !! the object to query
    INTEGER(I4B) :: ans
    !! the maximum total connectivity
  END FUNCTION obj_GetMaxTotalConnectivity
END INTERFACE

!----------------------------------------------------------------------------
!                                      GetMaxTotalQuadraturePoints@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-21
! summary: Returns the maximum total number of quadrature points
!
! Returns the number of quadrature points on the time element.
! The quadrature order is `order * scaleForQuadOrder`.
! The first call sets this order on the element `fe`.
! It then stores the number of points in `obj`.
! Later calls return the stored value.
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/GetMaxTotalQuadraturePoints_test_1.F90)
!
! See also: [[TimeFEDOF_:SetFE]]

INTERFACE
  MODULE FUNCTION obj_GetMaxTotalQuadraturePoints(obj) RESULT(ans)
    CLASS(TimeFEDOF_), INTENT(INOUT) :: obj
    !! the object to query
    INTEGER(I4B) :: ans
    !! the maximum total number of quadrature points
  END FUNCTION obj_GetMaxTotalQuadraturePoints
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetTimeWeights@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Get the weights that turn values of a function into time DOFs
!
! Returns the times at which you evaluate a function `f(t)`, and the
! weights that turn these values into the DOFs of `f` in the time basis:
!
! `DOF(a) = sum_b weights(a, b) * f(sampleTimes(b))`
!
! Lagrange basis: the DOFs are the values at the interpolation points.
!
! - With `times`, `sampleTimes` is `times` and `weights` is the identity
!   matrix. `times(a)` is the interpolation point of DOF `a`.
! - Without `times`, `sampleTimes` is `[0]` and all weights are 1.
!
! Hierarchical basis: DOFs 1 and 2 are the values at the ends of the time
! element. The others are the L2 projection of `f` minus its linear
! interpolation between the ends.
!
! - With `times = [t1, t2]`, the ends of the time element, `sampleTimes`
!   holds `t1`, `t2` and the quadrature points in time. For order 1 it
!   holds `t1` and `t2` only.
! - Without `times`, `sampleTimes` is `[0]`. The weight is 1 for DOFs 1 and
!   2, and 0 for the others.
!
! The result without `times` is the function `f(0)`, constant in time.
!
! @note
! Debug mode checks the size of `times` and that its values are distinct.
! It raises an error for any other basis.
! @endnote
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/GetTimeWeights_test_1.F90)
!   Lagrange and hierarchical basis
!
! See also: [[TimeFEDOF_:SetFE]]

INTERFACE
  MODULE SUBROUTINE obj_GetTimeWeights(obj, sampleTimes, weights, times)
    CLASS(TimeFEDOF_), INTENT(INOUT) :: obj
    !! time FEDOF; the method sets the order and the quadrature order of its
    !! element `fe`
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: sampleTimes(:)
    !! times at which the function is evaluated
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: weights(:, :)
    !! weights, one row for each time DOF and one column for each entry of
    !! `sampleTimes`
    REAL(DFP), OPTIONAL, INTENT(IN) :: times(:)
    !! Lagrange: interpolation point of each time DOF;
    !! hierarchical: start and end of the time element
  END SUBROUTINE obj_GetTimeWeights
END INTERFACE

!----------------------------------------------------------------------------
!                                                            SetFE@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the order and quadrature order of the time element
!
! Sets the order of the element `fe` to the cell order of `obj`.
! Then it sets the quadrature order of `fe` to
! `order * scaleForQuadOrder`.
!
! @note
! Call `Initiate` or `ImportFromToml` first, so that `fe` points to
! an element.
! @endnote
!
! Examples
!
! - [test 1](|classes|TimeFEDOF/examples/SetFE_test_1.F90)
!
! See also: [[TimeFEDOF_:GetFEPointer]]

INTERFACE
  MODULE SUBROUTINE obj_SetFE(obj)
    CLASS(TimeFEDOF_), INTENT(INOUT) :: obj
    !! time FEDOF; `SetFE` changes its element `fe`
  END SUBROUTINE obj_SetFE
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE TimeFEDOF_Class
