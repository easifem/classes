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

MODULE IterationData_Class
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeConvergenceOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: NormL2
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE
PRIVATE

PUBLIC :: IterationData_
PUBLIC :: IterationDataPointer_
PUBLIC :: TypeIterationData

!----------------------------------------------------------------------------
!                                                             IterationData_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-06-14
! summary: Data of one iterative solution procedure
!
! Holds the state of an iteration, such as a Picard or Newton loop.
! It stores the iteration number, the residual and solution errors,
! the tolerances and the convergence settings.
! It can also store the error history of every iteration.
!
! Use `Initiate` or `ImportFromToml` to set up an object.
! Use `IsConverged` to test the convergence.
!
! The constant `TypeIterationData` holds the default values.
!
! Examples
!
! - [test 1](|classes|IterationData/examples/Initiate_test_1.F90)
! - [test 2](|classes|IterationData/examples/ImportFromToml_test_2.F90)

TYPE :: IterationData_
  LOGICAL(LGT) :: isInit = math%no
  !! `.TRUE.` after `Initiate` or `ImportFromToml` has run
  LOGICAL(LGT) :: converged = math%no
  !! convergence status; `IsConverged` does not read it
  LOGICAL(LGT) :: storeHistory = math%no
  !! if true, the error of each iteration goes to the history arrays
  INTEGER(I4B) :: maxIter = 100_I4B
  !! maximum number of iterations allowed
  INTEGER(I4B) :: iterationNumber = math%zero_i
  !! current iteration number
  INTEGER(I4B) :: convergenceType = TypeConvergenceOpt%relative
  !! type of convergence test: relative, absolute or both
  INTEGER(I4B) :: convergenceIn = TypeConvergenceOpt%res
  !! quantity to test: residual, solution or both
  INTEGER(I4B) :: normType = NormL2
  !! error norm type
  REAL(DFP) :: residualError0 = math%zero
  !! initial residual error
  REAL(DFP) :: residualError = math%zero
  !! current residual error
  REAL(DFP) :: residualRelTolerance = 1.0E-5_DFP
  !! relative tolerance for the residual
  REAL(DFP) :: residualAbsTolerance = 1.0E-5_DFP
  !! absolute tolerance for the residual
  REAL(DFP) :: solutionError0 = math%zero
  !! initial solution error
  REAL(DFP) :: solutionError = math%zero
  !! current solution error
  REAL(DFP) :: solutionRelTolerance = 1.0E-5_DFP
  !! relative tolerance for the solution
  REAL(DFP) :: solutionAbsTolerance = 1.0E-5_DFP
  !! absolute tolerance for the solution
  REAL(DFP) :: timeAtStart = math%zero
  !! time at the start of the iteration
  REAL(DFP) :: timeAtEnd = math%zero
  !! time at the end of the iteration
  TYPE(String) :: name
  !! name of the iteration scheme
  REAL(DFP), ALLOCATABLE :: residualHistory(:)
  !! residual error of each iteration
  REAL(DFP), ALLOCATABLE :: solutionHistory(:)
  !! solution error of each iteration

CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate the iteration data
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Reset the iteration data and free the history arrays
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Print the iteration data
  PROCEDURE, PUBLIC, PASS(obj) :: IsConverged => obj_IsConverged
  !! Return true if the convergence criterion holds
  PROCEDURE, PUBLIC, PASS(obj) :: GetMaxIter => obj_GetMaxIter
  !! Get `maxIter`
  PROCEDURE, PUBLIC, PASS(obj) :: GetNormType => obj_GetNormType
  !! Get `normType`
  PROCEDURE, PUBLIC, PASS(obj) :: GetIterationNumber => &
    obj_GetIterationNumber
  !! Get `iterationNumber`
  PROCEDURE, PUBLIC, PASS(obj) :: SetResidualError0 => obj_SetResidualError0
  !! Set `residualError0`
  PROCEDURE, PUBLIC, PASS(obj) :: SetResidualError => obj_SetResidualError
  !! Set `residualError`
  PROCEDURE, PUBLIC, PASS(obj) :: SetSolutionError0 => obj_SetSolutionError0
  !! Set `solutionError0`
  PROCEDURE, PUBLIC, PASS(obj) :: SetSolutionError => obj_SetSolutionError
  !! Set `solutionError`
  PROCEDURE, PUBLIC, PASS(obj) :: SetIterationNumber => &
    obj_SetIterationNumber
  !! Set `iterationNumber`
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import the data from a toml table
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import the data from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, &
    ImportFromToml2
  !! Generic name for `ImportFromToml1` and `ImportFromToml2`
END TYPE IterationData_

!----------------------------------------------------------------------------
!                                                          TypeIterationData
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Constant holding the default values of `IterationData_`
!
! Use it to read a default, for example `TypeIterationData%maxIter`.
! It is a parameter, so you cannot change it.

TYPE(IterationData_), PARAMETER :: TypeIterationData = IterationData_()

!----------------------------------------------------------------------------
!                                                      IterationDataPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to an `IterationData_` object
!
! Use it to build arrays of pointers to `IterationData_` objects.

TYPE :: IterationDataPointer_
  CLASS(IterationData_), POINTER :: ptr => NULL()
  !! pointer to the iteration data
END TYPE IterationDataPointer_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-13
! summary: Initiate iteration data
!
! Resets `obj` and sets the values you pass.
! An argument you leave out gets its default from `TypeIterationData`.
! It also sets `isInit` to true.
!
! If `storeHistory` is true, it allocates `residualHistory` and
! `solutionHistory` with bounds `0:maxIter`.
!
! Changes:
!   - 2026-12-15: Omitted arguments get the defaults of the type, not zero
!   - 2026-12-15: Added optional arguments `storeHistory` and `name`
!
! Examples
!
! - [test 1](|classes|IterationData/examples/Initiate_test_1.F90)
! - [test 2](|classes|IterationData/examples/Initiate_test_2.F90)
! - [test 3](|classes|IterationData/examples/Initiate_test_3.F90)
!   with the error history
!
! See also: [[IterationData_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate( &
    obj, maxIter, iterationNumber, residualError0, residualError, &
    residualRelTolerance, residualAbsTolerance, solutionError0, &
    solutionError, solutionRelTolerance, solutionAbsTolerance, &
    convergenceType, convergenceIn, normType, converged, &
    timeAtStart, timeAtEnd, storeHistory, name)
    CLASS(IterationData_), INTENT(INOUT) :: obj
    !! iteration data to initiate
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! maximum number of iterations; default 100
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: iterationNumber
    !! current iteration number; default 0
    REAL(DFP), OPTIONAL, INTENT(IN) :: residualError0
    !! initial residual error; default 0
    REAL(DFP), OPTIONAL, INTENT(IN) :: residualError
    !! current residual error; default 0
    REAL(DFP), OPTIONAL, INTENT(IN) :: residualRelTolerance
    !! relative tolerance for the residual; default `1.0E-5`
    REAL(DFP), OPTIONAL, INTENT(IN) :: residualAbsTolerance
    !! absolute tolerance for the residual; default `1.0E-5`
    REAL(DFP), OPTIONAL, INTENT(IN) :: solutionError0
    !! initial solution error; default 0
    REAL(DFP), OPTIONAL, INTENT(IN) :: solutionError
    !! current solution error; default 0
    REAL(DFP), OPTIONAL, INTENT(IN) :: solutionRelTolerance
    !! relative tolerance for the solution; default `1.0E-5`
    REAL(DFP), OPTIONAL, INTENT(IN) :: solutionAbsTolerance
    !! absolute tolerance for the solution; default `1.0E-5`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: convergenceType
    !! type of convergence check; default `TypeConvergenceOpt%relative`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: convergenceIn
    !! quantity to check, residual and/or solution;
    !! default `TypeConvergenceOpt%res`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: normType
    !! error norm type; default `NormL2`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: converged
    !! convergence status; default `.FALSE.`
    REAL(DFP), OPTIONAL, INTENT(IN) :: timeAtStart
    !! starting time; default 0
    REAL(DFP), OPTIONAL, INTENT(IN) :: timeAtEnd
    !! end time; default 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: storeHistory
    !! if true, store the error of each iteration; default `.FALSE.`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! name of the iteration scheme; default is an empty string
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-07-13
! summary: Deallocate the IterationData_
!
! Resets `obj` to the default values stored in `TypeIterationData`.
! For example, `isInit` becomes `.FALSE.` and `maxIter` becomes 100.
! It sets `name` to an empty string.
! It frees `residualHistory` and `solutionHistory` when they exist.
!
! Changes:
!   - 2026-12-15: Resets to the defaults of the type, not to zero, and
!     also resets `storeHistory` and `name`
!
! Examples
!
! - [test 1](|classes|IterationData/examples/Deallocate_test_1.F90)
! - [test 2](|classes|IterationData/examples/Deallocate_test_2.F90)
!   reuses the object after a run with history

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(IterationData_), INTENT(INOUT) :: obj
    !! iteration data to reset
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-07-13
! summary: Display the IterationData_
!
! Prints `msg`, then prints the value of each component of `obj`.
! It prints the history arrays if they exist.
!
! Changes:
!   - 2026-12-15: `obj` is `INTENT(IN)`
!   - 2026-12-15: Also prints `name`
!
! Examples
!
! - [test 1](|classes|IterationData/examples/Display_test_1.F90)
! - [test 2](|classes|IterationData/examples/Display_test_2.F90)
!   with a read-only object
! - [test 3](|classes|IterationData/examples/Display_test_3.F90)
!   writes to a file

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo)
    CLASS(IterationData_), INTENT(IN) :: obj
    !! iteration data to print
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the data
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number to write to
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                        IsConverged@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-13
! summary: Returns true if the convergence criterion holds
!
! Checks the current errors against the tolerances stored in `obj`.
! `convergenceIn` selects what to check.
! It can be the residual, the solution or both.
! If both, each check must pass.
!
! `convergenceType` selects the test. With `E`, `E0`, `rtol` and
! `atol` for the current error, initial error and tolerances:
!
! - relative: `E <= rtol * E0`
! - absolute: `E <= atol`
! - both: `E <= rtol * E0 + atol`
!
! This function does not read `converged` or `maxIter`.
!
! @warning
! If `convergenceIn` or `convergenceType` has an unknown value, `ans`
! is not set. Debug builds raise an error in this case.
! @endwarning
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if the criterion holds
!
! Changes:
!   - 2026-12-15: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|IterationData/examples/IsConverged_test_1.F90)
! - [test 2](|classes|IterationData/examples/IsConverged_test_2.F90)
! - [test 3](|classes|IterationData/examples/IsConverged_test_3.F90)
!   with a read-only object

INTERFACE
  MODULE FUNCTION obj_IsConverged(obj) RESULT(ans)
    CLASS(IterationData_), INTENT(IN) :: obj
    !! iteration data to check
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the criterion holds
  END FUNCTION obj_IsConverged
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetMaxIter@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-13
! summary: Returns the maximum number of iterations
!
! Returns the value of `maxIter` stored in `obj`.
!
! Returns:
!   ans : INTEGER(I4B) - maximum number of iterations
!
! Changes:
!   - 2026-12-15: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|IterationData/examples/GetMaxIter_test_1.F90)
! - [test 2](|classes|IterationData/examples/GetMaxIter_test_2.F90)
!   with a read-only object

INTERFACE
  MODULE FUNCTION obj_GetMaxIter(obj) RESULT(ans)
    CLASS(IterationData_), INTENT(IN) :: obj
    !! iteration data
    INTEGER(I4B) :: ans
    !! maximum number of iterations
  END FUNCTION obj_GetMaxIter
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetNormType@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-13
! summary: Returns the error norm type
!
! Returns the value of `normType` stored in `obj`.
!
! Returns:
!   ans : INTEGER(I4B) - error norm type
!
! Changes:
!   - 2026-12-15: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|IterationData/examples/GetNormType_test_1.F90)
! - [test 2](|classes|IterationData/examples/GetNormType_test_2.F90)
!   with a read-only object

INTERFACE
  MODULE FUNCTION obj_GetNormType(obj) RESULT(ans)
    CLASS(IterationData_), INTENT(IN) :: obj
    !! iteration data
    INTEGER(I4B) :: ans
    !! error norm type
  END FUNCTION obj_GetNormType
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetIterationNumber@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-13
! summary: Returns the current iteration number
!
! Returns the value of `iterationNumber` stored in `obj`.
!
! Returns:
!   ans : INTEGER(I4B) - current iteration number
!
! Changes:
!   - 2026-12-15: `obj` is `INTENT(IN)`
!
! Examples
!
! - [test 1](|classes|IterationData/examples/GetIterationNumber_test_1.F90)
! - [test 2](|classes|IterationData/examples/GetIterationNumber_test_2.F90)
!   with a read-only object

INTERFACE
  MODULE FUNCTION obj_GetIterationNumber(obj) RESULT(ans)
    CLASS(IterationData_), INTENT(IN) :: obj
    !! iteration data
    INTEGER(I4B) :: ans
    !! current iteration number
  END FUNCTION obj_GetIterationNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                 SetResidualError0@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Set the initial residual error
!
! Sets `residualError0` to `VALUE`.
! The relative convergence test uses this value as reference.
!
! Examples
!
! - [test 1](|classes|IterationData/examples/SetResidualError0_test_1.F90)
!
! See also: [[IterationData_:IsConverged]]

INTERFACE
  MODULE SUBROUTINE obj_SetResidualError0(obj, VALUE)
    CLASS(IterationData_), INTENT(INOUT) :: obj
    !! iteration data
    REAL(DFP), INTENT(IN) :: VALUE
    !! initial residual error
  END SUBROUTINE obj_SetResidualError0
END INTERFACE

!----------------------------------------------------------------------------
!                                                 SetResidualError@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Set the current residual error
!
! Sets `residualError` to `VALUE`.
!
! If `storeHistory` is true, it also stores `VALUE` in
! `residualHistory` at position `iterationNumber`.
!
! @warning
! With `storeHistory` true, `residualHistory` must exist.
! `iterationNumber` must be within its bounds.
! Debug builds raise an error if not, and do not store the history.
! @endwarning
!
! Changes:
!   - 2026-12-15: Debug builds check the history array and its bounds
!
! Examples
!
! - [test 1](|classes|IterationData/examples/SetResidualError_test_1.F90)
! - [test 2](|classes|IterationData/examples/SetResidualError_test_2.F90)
!   with an iteration number out of bounds

INTERFACE
  MODULE SUBROUTINE obj_SetResidualError(obj, VALUE)
    CLASS(IterationData_), INTENT(INOUT) :: obj
    !! iteration data
    REAL(DFP), INTENT(IN) :: VALUE
    !! current residual error
  END SUBROUTINE obj_SetResidualError
END INTERFACE

!----------------------------------------------------------------------------
!                                                 SetSolutionError0@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Set the initial solution error
!
! Sets `solutionError0` to `VALUE`.
! The relative convergence test uses this value as reference.
!
! Examples
!
! - [test 1](|classes|IterationData/examples/SetSolutionError0_test_1.F90)
!
! See also: [[IterationData_:IsConverged]]

INTERFACE
  MODULE SUBROUTINE obj_SetSolutionError0(obj, VALUE)
    CLASS(IterationData_), INTENT(INOUT) :: obj
    !! iteration data
    REAL(DFP), INTENT(IN) :: VALUE
    !! initial solution error
  END SUBROUTINE obj_SetSolutionError0
END INTERFACE

!----------------------------------------------------------------------------
!                                                 SetSolutionError@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Set the current solution error
!
! Sets `solutionError` to `VALUE`.
!
! If `storeHistory` is true, it also stores `VALUE` in
! `solutionHistory` at position `iterationNumber`.
!
! @warning
! With `storeHistory` true, `solutionHistory` must exist.
! `iterationNumber` must be within its bounds.
! Debug builds raise an error if not, and do not store the history.
! @endwarning
!
! Changes:
!   - 2026-12-15: Debug builds check the history array and its bounds
!
! Examples
!
! - [test 1](|classes|IterationData/examples/SetSolutionError_test_1.F90)
! - [test 2](|classes|IterationData/examples/SetSolutionError_test_2.F90)
!   with an iteration number out of bounds

INTERFACE
  MODULE SUBROUTINE obj_SetSolutionError(obj, VALUE)
    CLASS(IterationData_), INTENT(INOUT) :: obj
    !! iteration data
    REAL(DFP), INTENT(IN) :: VALUE
    !! current solution error
  END SUBROUTINE obj_SetSolutionError
END INTERFACE

!----------------------------------------------------------------------------
!                                                 SetIterationNumber@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-14
! summary: Set the current iteration number
!
! Sets `iterationNumber` to `VALUE`.
! The error setters use this number as the position in the history
! arrays.
!
! Examples
!
! - [test 1](|classes|IterationData/examples/SetIterationNumber_test_1.F90)
!
! See also: [[IterationData_:SetResidualError]],
! [[IterationData_:SetSolutionError]]

INTERFACE
  MODULE SUBROUTINE obj_SetIterationNumber(obj, VALUE)
    CLASS(IterationData_), INTENT(INOUT) :: obj
    !! iteration data
    INTEGER(I4B), INTENT(IN) :: VALUE
    !! current iteration number
  END SUBROUTINE obj_SetIterationNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-07-09
! summary: Import the iteration data from a toml table
!
! Resets `obj`, then reads its components from `table`.
! It sets `isInit` to true.
! Every key is optional.
! A missing key gets the default of `TypeIterationData`.
! A missing `name` gives an empty string.
!
! The keys are:
!
! - `name`, a string
! - `storeHistory`, a logical
! - `maxIter`, an integer
! - `residualRelativeTolerance` and `residualAbsoluteTolerance`
! - `solutionRelativeTolerance` and `solutionAbsoluteTolerance`
! - `convergenceType`: `"relative"`, `"absolute"` or `"both"`
! - `convergenceIn`: `"residual"`, `"solution"` or `"both"`
! - `normType`: `"L1"`, `"L2"` or `"Infinity"`
!
! If `storeHistory` is true, it allocates `residualHistory` and
! `solutionHistory` with bounds `0:maxIter`.
!
! Changes:
!   - 2026-12-15: `name`, `convergenceType`, `convergenceIn` and
!     `normType` are optional
!
! Examples
!
! - [test 1](|classes|IterationData/examples/ImportFromToml_test_1.F90)
! - [test 3](|classes|IterationData/examples/ImportFromToml_test_3.F90)
!   with missing keys
!
! See also: [[IterationData_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(IterationData_), INTENT(INOUT) :: obj
    !! iteration data to fill
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                 ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Import the iteration data from a toml file
!
! Reads a toml file, finds the table called `tomlName` and fills `obj`
! from it.
! Pass the file as `afile` or as `filename`.
! The keys are the same as in [[IterationData_:ImportFromToml1]].
! If `printToml` is true, it also prints the table on the screen.
!
! Changes:
!   - 2026-12-15: `printToml` prints the table; before, it had no effect
!
! Examples
!
! - [test 2](|classes|IterationData/examples/ImportFromToml_test_2.F90)
!   reads `iterationdata_example.toml`
! - [test 4](|classes|IterationData/examples/ImportFromToml_test_4.F90)
!   prints the table
!
! See also: [[IterationData_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2( &
    obj, tomlName, afile, filename, printToml)
    CLASS(IterationData_), INTENT(INOUT) :: obj
    !! iteration data to fill
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the table that holds the data
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file, already open
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the table on `stdout`; default `.FALSE.`
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE IterationData_Class
