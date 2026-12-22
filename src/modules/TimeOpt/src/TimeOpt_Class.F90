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

MODULE TimeOpt_Class
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

PRIVATE
PUBLIC :: TimeOpt_, TypeTimeOpt

!----------------------------------------------------------------------------
!                                                                   TimeOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-06-11
! summary: This class contains options related to time discretization
!
! The object holds the time dependency of a problem, the time range
! and the time step size. It also tracks the current time and the
! current time step.
!
! The components `static`, `steady`, `pseudostatic`, `transient` and
! `dynamic` are integer codes. `timeDependency` holds one of them.
! The codes of `static` and `steady` are equal. The codes of
! `transient` and `dynamic` are equal.
!
! `TypeTimeOpt` is a constant object that holds the default values.

TYPE :: TimeOpt_
  LOGICAL(LGT) :: isInit = math%no
  !! `.TRUE.` after `ImportFromToml` initiates the object
  INTEGER(I4B) :: static = math%zero_i
  !! code of a static problem
  INTEGER(I4B) :: steady = math%zero_i
  !! code of a steady problem, equal to `static`
  INTEGER(I4B) :: pseudostatic = math%one_i
  !! code of a pseudostatic problem
  INTEGER(I4B) :: transient = math%two_i
  !! code of a transient problem
  INTEGER(I4B) :: dynamic = math%two_i
  !! code of a dynamic problem, equal to `transient`
  INTEGER(I4B) :: default = math%two_i
  !! code of the default time dependency, which is transient
  INTEGER(I4B) :: timeDependency = math%two_i
  !! code of the time dependency of the problem
  !! one of `static`, `steady`, `pseudostatic`, `transient`, `dynamic`
  CHARACTER(9) :: default_char = "TRANSIENT"
  !! name of the default time dependency
  INTEGER(I4B) :: totalTimeSteps = math%one_i
  !! total number of time steps
  INTEGER(I4B) :: currentTimeStep = math%one_i
  !! number of the current time step
  REAL(DFP) :: currentTime = math%zero
  !! current time
  REAL(DFP) :: dt = math%zero
  !! time step size
  REAL(DFP) :: startTime = math%zero
  !! start time
  REAL(DFP) :: endTime = math%zero
  !! end time

CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: ToNumber => obj_ToNumber
  !! Convert time option name to number
  PROCEDURE, PUBLIC, PASS(obj) :: ToString => obj_ToString
  !! Convert `timeDependency` to string
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the object information
  PROCEDURE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import the options from a toml table
  PROCEDURE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import the options from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, &
    ImportFromToml2
  !! Import from toml
  PROCEDURE, PUBLIC, PASS(obj) :: GetTimeStepSize => obj_GetTimeStepSize
  !! Get time step size
  PROCEDURE, PUBLIC, PASS(obj) :: GetCurrentTime => obj_GetCurrentTime
  !! Get current time
  PROCEDURE, PUBLIC, PASS(obj) :: GetCurrentTimeStep => &
    obj_GetCurrentTimeStep
  !! Get current time step
  PROCEDURE, PUBLIC, PASS(obj) :: GetTotalTimeSteps => obj_GetTotalTimeSteps
  !! Get total number of time steps
  PROCEDURE, PUBLIC, PASS(obj) :: UpdateTimeStep => obj_UpdateTimeStep
  !! Update time step
  PROCEDURE, PUBLIC, PASS(obj) :: UpdateCurrentTime => obj_UpdateCurrentTime
  !! Update current time
  PROCEDURE, PUBLIC, PASS(obj) :: GetStartTime => obj_GetStartTime
  !! Get start time of the simulation
  PROCEDURE, PUBLIC, PASS(obj) :: GetEndTime => obj_GetEndTime
  !! Get end time of the simulation
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Reset the object to its default state
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! Return the initiation flag of the object
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Set the time options
END TYPE TimeOpt_

!----------------------------------------------------------------------------
!                                                             TimeOpt
!----------------------------------------------------------------------------

TYPE(TimeOpt_), PARAMETER :: TypeTimeOpt = TimeOpt_()

!----------------------------------------------------------------------------
!                                                            ToString@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary:  Convert `timeDependency` to string
!
! Returns the name of the time dependency stored in `obj`.
! The name is one of `"STATIC"`, `"PSEUDOSTATIC"` or `"TRANSIENT"`.
!
! The values of `steady` and `static` are equal. A steady problem
! returns `"STATIC"`. The values of `dynamic` and `transient` are equal.
! A dynamic problem returns `"TRANSIENT"`.
!
! If the value is not known, the result is an empty string.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - name of the time dependency
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/ToString_test_1.F90)
!
! See also: [[TimeOpt_:ToNumber]]

INTERFACE
  MODULE FUNCTION obj_ToString(obj) RESULT(ans)
    CLASS(TimeOpt_), INTENT(IN) :: obj
    !! time option object
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of `obj%timeDependency`
  END FUNCTION obj_ToString
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   ToNumber
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary: Convert the name of a time dependency to its number
!
! Returns the integer code for `name`. The match ignores case.
!
! - `"STATIC"` and `"STEADY"` return `steady`.
! - `"TRANSIENT"` and `"DYNAMIC"` return `dynamic`.
! - `"PSEUDOSTATIC"` returns `pseudostatic`.
!
! Any other name returns `default`, the code of a transient problem.
!
! Returns:
!   ans : INTEGER(I4B) - code of the time dependency
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/ToNumber_test_1.F90)
!
! See also: [[TimeOpt_:ToString]]

INTERFACE
  MODULE FUNCTION obj_ToNumber(obj, name) RESULT(ans)
    CLASS(TimeOpt_), INTENT(IN) :: obj
    !! time option object
    CHARACTER(*), INTENT(IN) :: name
    !! name of the time dependency, in any case
    INTEGER(I4B) :: ans
    !! code of the time dependency
  END FUNCTION obj_ToNumber
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary: Display the content of a time option object
!
! Prints `msg`, then one line for each component of `obj`.
! The output goes to the screen unless you pass `unitno`.
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(TimeOpt_), INTENT(in) :: obj
    !! time option object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the components
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output; default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary: Import `TimeOpt_` from toml table
!
! Reads the time options from a toml table.
! If `obj` is already initiated, nothing happens.
!
! The table can hold the following keys. A missing key takes the
! default shown.
!
!```toml
! [timeOpt]
! timeDependency = "Transient"
! # "Static", "Steady", "Pseudostatic", "Transient", "Dynamic"
! totalTimeSteps = 1
! dt = 0.0
! startTime = 0.0
! endTime = 0.0
!```
!
! The key `timeDependency` is not case sensitive.
!
! The method fills in a missing value from the others.
!
! 1. If the table has `startTime`, `endTime` and `totalTimeSteps`,
!    `dt` is `(endTime - startTime) / totalTimeSteps`.
! 2. If the table has `startTime`, `endTime` and `dt`, `totalTimeSteps`
!    is `(endTime - startTime) / dt`, rounded up. A relative tolerance
!    of `1.0E-10` stops round-off from adding a step.
! 3. If the table has `startTime`, `totalTimeSteps` and `dt`, `endTime`
!    is `startTime + dt * totalTimeSteps`.
!
! If the table has all four values, the method keeps them as given.
!
! The current time is set to `startTime`, and the current time step to 1.
!
! @note
! If you give all four values, `endTime - startTime` must be equal to
! `dt * totalTimeSteps`. Debug builds raise an error if the relative
! difference is larger than `1.0E-6`.
! @endnote
!
! Changes:
!   - 2026-12-22: The current time is set to `startTime`
!   - 2026-12-15: Round-off no longer adds a step to `totalTimeSteps`
!   - 2026-12-15: The table can hold all four time values
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/ImportFromToml_test_1.F90)
! - [test 3](|classes|TimeOpt/examples/ImportFromToml_test_3.F90)
! - [test 4](|classes|TimeOpt/examples/ImportFromToml_test_4.F90)
! - [test 5](|classes|TimeOpt/examples/ImportFromToml_test_5.F90)
! - [test 7](|classes|TimeOpt/examples/ImportFromToml_test_7.F90)
!
! See also: [[TimeOpt_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(TimeOpt_), INTENT(INOUT) :: obj
    !! time option object
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the time options
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ImportFromToml@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary:  Import `TimeOpt_` from toml file
!
! Reads the time options from the table `tomlName` of a toml file.
! Pass the file by `afile` or by `filename`.
! If `printToml` is `.TRUE.`, the method prints the table before it
! reads the options. The output goes to the current unit of `Display`,
! which is the screen by default.
! The keys and the rules are the same as in [[TimeOpt_:ImportFromToml1]].
!
! Changes:
!   - 2026-12-22: The current time is set to `startTime`
!   - 2026-12-15: `printToml` prints the table
!
! Examples
!
! - [test 2](|classes|TimeOpt/examples/ImportFromToml_test_2.F90)
! - [test 5](|classes|TimeOpt/examples/ImportFromToml_test_5.F90)
! - [test 6](|classes|TimeOpt/examples/ImportFromToml_test_6.F90)
! - [test 7](|classes|TimeOpt/examples/ImportFromToml_test_7.F90)
!
! See also: [[TimeOpt_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, &
                                        filename, printToml)
    CLASS(TimeOpt_), INTENT(INOUT) :: obj
    !! time option object
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the toml table that holds the time options
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! toml file, used when `filename` is not given
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the toml file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if `.TRUE.`, print the toml table; default is `.FALSE.`
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  SetParam
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-07-01
! summary:  Set parameters for `TimeOpt_`
!
! Sets the components of `obj` for each argument that is present.
! Components without an argument keep their value.
! The method does not check the values and does not compute `dt`,
! `endTime` or `totalTimeSteps` from the others.
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/SetParam_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_SetParam(obj, timeDependency, totalTimeSteps, &
                                 currentTimeStep, currentTime, dt, &
                                 startTime, endTime)
    CLASS(TimeOpt_), INTENT(INOUT) :: obj
    !! time option object
    INTEGER(I4B), INTENT(IN), OPTIONAL :: timeDependency
    !! time dependency code, see [[TimeOpt_:ToNumber]]
    INTEGER(I4B), INTENT(IN), OPTIONAL :: totalTimeSteps
    !! total number of time steps
    INTEGER(I4B), INTENT(IN), OPTIONAL :: currentTimeStep
    !! current time step
    REAL(DFP), INTENT(IN), OPTIONAL :: currentTime
    !! current time
    REAL(DFP), INTENT(IN), OPTIONAL :: dt
    !! time step size
    REAL(DFP), INTENT(IN), OPTIONAL :: startTime
    !! start time
    REAL(DFP), INTENT(IN), OPTIONAL :: endTime
    !! end time
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 GetTimeStep
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-09
! summary: Get time step size
!
! Returns the time step size `dt` of `obj`.
!
! Returns:
!   ans : REAL(DFP) - time step size
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/GetTimeStepSize_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetTimeStepSize(obj) RESULT(ans)
    CLASS(TimeOpt_), INTENT(IN) :: obj
    !! time option object
    REAL(DFP) :: ans
    !! time step size
  END FUNCTION obj_GetTimeStepSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                             GetCurrentTime
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-09
! summary: Get current time
!
! Returns the current time of `obj`.
!
! Returns:
!   ans : REAL(DFP) - current time
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/GetCurrentTime_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetCurrentTime(obj) RESULT(ans)
    CLASS(TimeOpt_), INTENT(IN) :: obj
    !! time option object
    REAL(DFP) :: ans
    !! current time
  END FUNCTION obj_GetCurrentTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetCurrentTimeStep
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-09
! summary: Get current time step
!
! Returns the number of the current time step of `obj`.
!
! Returns:
!   ans : INTEGER(I4B) - current time step
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/GetCurrentTimeStep_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetCurrentTimeStep(obj) RESULT(ans)
    CLASS(TimeOpt_), INTENT(IN) :: obj
    !! time option object
    INTEGER(I4B) :: ans
    !! current time step
  END FUNCTION obj_GetCurrentTimeStep
END INTERFACE

!----------------------------------------------------------------------------
!                                                          GetTotalTimeSteps
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-09
! summary: Get total number of time steps
!
! Returns the total number of time steps of `obj`.
!
! Returns:
!   ans : INTEGER(I4B) - total number of time steps
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/GetTotalTimeSteps_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_GetTotalTimeSteps(obj) RESULT(ans)
    CLASS(TimeOpt_), INTENT(IN) :: obj
    !! time option object
    INTEGER(I4B) :: ans
    !! total number of time steps
  END FUNCTION obj_GetTotalTimeSteps
END INTERFACE

!----------------------------------------------------------------------------
!                                                              UpdateTimeStep
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-09
! summary: Advance the time step counter by one
!
! Adds one to `currentTimeStep`.
! This method does not change `currentTime`.
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/UpdateTimeStep_test_1.F90)
!
! See also: [[TimeOpt_:UpdateCurrentTime]]

INTERFACE
  MODULE SUBROUTINE obj_UpdateTimeStep(obj)
    CLASS(TimeOpt_), INTENT(INOUT) :: obj
    !! time option object
  END SUBROUTINE obj_UpdateTimeStep
END INTERFACE

!----------------------------------------------------------------------------
!                                                           UpdateCurrentTime
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-09
! summary: Advance the current time by one time step size
!
! Adds the time step size `dt` to `currentTime`.
! This method does not change `currentTimeStep`.
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/UpdateCurrentTime_test_1.F90)
!
! See also: [[TimeOpt_:UpdateTimeStep]]

INTERFACE
  MODULE SUBROUTINE obj_UpdateCurrentTime(obj)
    CLASS(TimeOpt_), INTENT(INOUT) :: obj
    !! time option object
  END SUBROUTINE obj_UpdateCurrentTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  GetEndTime
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-09
! summary: Get the end time of the simulation
!
! Returns the end time `endTime` of `obj`.
!
! Returns:
!   ans : REAL(DFP) - end time
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/GetEndTime_test_1.F90)
!
! See also: [[TimeOpt_:GetStartTime]]

INTERFACE
  MODULE FUNCTION obj_GetEndTime(obj) RESULT(ans)
    CLASS(TimeOpt_), INTENT(IN) :: obj
    !! time option object
    REAL(DFP) :: ans
    !! end time
  END FUNCTION obj_GetEndTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                               GetStartTime
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-09
! summary: Get the start time of the simulation
!
! Returns the start time `startTime` of `obj`.
!
! Returns:
!   ans : REAL(DFP) - start time
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/GetStartTime_test_1.F90)
!
! See also: [[TimeOpt_:GetEndTime]]

INTERFACE
  MODULE FUNCTION obj_GetStartTime(obj) RESULT(ans)
    CLASS(TimeOpt_), INTENT(IN) :: obj
    !! time option object
    REAL(DFP) :: ans
    !! start time
  END FUNCTION obj_GetStartTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Deallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-09
! summary: Reset the time option object to its default state
!
! Sets every component of `obj` back to its default value.
! After this call, `obj` is not initiated.
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/Deallocate_test_1.F90)
!
! See also: [[TimeOpt_:IsInitiated]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(TimeOpt_), INTENT(INOUT) :: obj
    !! time option object
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                                IsInitiated
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-09
! summary: Return the initiation flag of the time option object
!
! Returns `.TRUE.` after `ImportFromToml` initiates `obj`, and `.FALSE.`
! otherwise.
! Reading the options with `ImportFromToml` initiates the object.
! `Deallocate` resets it to the not initiated state.
!
! Changes:
!   - 2026-12-15: `obj` is `INTENT(IN)`
!
! Returns:
!   ans : LOGICAL(LGT) - the value of `obj%isInit`
!
! Examples
!
! - [test 1](|classes|TimeOpt/examples/IsInitiated_test_1.F90)
! - [test 2](|classes|TimeOpt/examples/IsInitiated_test_2.F90)
!
! See also: [[TimeOpt_:Deallocate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(TimeOpt_), INTENT(IN) :: obj
    !! time option object
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `ImportFromToml` initiated `obj`
  END FUNCTION obj_IsInitiated
END INTERFACE

END MODULE TimeOpt_Class
