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
!

MODULE CPUTime_Class
USE GlobalData, ONLY: DFP, I4B, LGT
USE ExceptionHandler_Class, ONLY: e
!$ USE OMP_LIB
IMPLICIT NONE
PRIVATE

PUBLIC :: CPUTime_
PUBLIC :: CPUTimePointer_

!----------------------------------------------------------------------------
!                                                                 CPUTime_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-25
! summary:  Stopwatch that measures CPU time and, with OpenMP, wall time.
!
! `CPUTime_` stores a start time and an end time. The elapsed time is
! the difference of the two. Times are in seconds.
!
! A typical use has four steps.
!
! 1. Call `SetStartTime` before the code to measure.
! 2. Run the code.
! 3. Call `SetEndTime` after the code.
! 4. Call `GetTime` to read the elapsed CPU time.
!
! The wall time components and `GetWTime` exist only when the library is
! compiled with OpenMP.

TYPE :: CPUTime_
  REAL(DFP) :: t1 = 0.0_DFP
  !! CPU time at the start, set by `SetStartTime`
  REAL(DFP) :: t2 = 0.0_DFP
  !! CPU time at the end, set by `SetEndTime`
  ! wt1: wall time at the start (OpenMP only)
  ! wt2: wall time at the end (OpenMP only)
!$ REAL(DFP) :: wt1 = 0.0_DFP
!$ REAL(DFP) :: wt2 = 0.0_DFP
CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Reset the start and end times to zero
  PROCEDURE, PUBLIC, PASS(obj) :: SetStartTime => obj_SetStartTime
  !! Record the start time
  PROCEDURE, PUBLIC, PASS(obj) :: SetEndTime => obj_SetEndTime
  !! Record the end time
  PROCEDURE, PUBLIC, PASS(obj) :: GetTime => obj_GetTime
  !! Get the elapsed CPU time
  ! GetWTime: get the elapsed wall time (OpenMP only)
!$ PROCEDURE, PUBLIC, PASS(obj) :: GetWTime => obj_GetWTime
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the start, end and elapsed times
  PROCEDURE, PUBLIC, PASS(obj) :: GetStringForKernelLog => &
    obj_GetStringForKernelLog
  !! Get one line of a kernel log file
  PROCEDURE, PUBLIC, PASS(obj) :: GetHeaderForKernelLog => &
    obj_GetHeaderForKernelLog
  !! Get the header line of a kernel log file
END TYPE CPUTime_

!----------------------------------------------------------------------------
!                                                             CPUTimePointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-25
! summary:  Wrapper that holds a pointer to a [[CPUTime_]] object.
!
! Use it to build arrays of pointers to `CPUTime_` objects.

TYPE :: CPUTimePointer_
  CLASS(CPUTime_), POINTER :: ptr => NULL()
  !! pointer to a `CPUTime_` object; null by default
END TYPE CPUTimePointer_

!----------------------------------------------------------------------------
!                                                               TypeCPUTime
!----------------------------------------------------------------------------

! TYPE(CPUTime_) :: TypeCPUTime
! !$OMP THREADPRIVATE( TypeCPUTime )

!----------------------------------------------------------------------------
!                                                         Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-25
! summary:  Reset the start and end times to zero.
!
! This routine sets `obj%t1` and `obj%t2` to zero.
! With OpenMP, it also sets `obj%wt1` and `obj%wt2` to zero.
! After it, `GetTime` returns zero.
! Call `SetStartTime` to start the clock.
!
! Examples
!
! - [test 1](|classes|CPUTime/examples/Initiate_test_1.F90)
!
! See also: [[CPUTime_:SetStartTime]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj)
    CLASS(CPUTime_), INTENT(INOUT) :: obj
    !! the `CPUTime_` object
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                       SetStartTime@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-25
! summary:  Record the start time.
!
! This routine stores the current CPU time in `obj%t1`.
! With OpenMP, it also stores the current wall time in `obj%wt1`.
!
! Examples
!
! - [test 1](|classes|CPUTime/examples/GetTime_test_1.F90)
!
! See also: [[CPUTime_:SetEndTime]], [[CPUTime_:GetTime]]

INTERFACE
  MODULE SUBROUTINE obj_SetStartTime(obj)
    CLASS(CPUTime_), INTENT(INOUT) :: obj
    !! the `CPUTime_` object
  END SUBROUTINE obj_SetStartTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                        SetEndTime@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-25
! summary:  Record the end time.
!
! This routine stores the current CPU time in `obj%t2`.
! With OpenMP, it also stores the current wall time in `obj%wt2`.
!
! Examples
!
! - [test 1](|classes|CPUTime/examples/GetTime_test_1.F90)
!
! See also: [[CPUTime_:SetStartTime]], [[CPUTime_:GetTime]]

INTERFACE
  MODULE SUBROUTINE obj_SetEndTime(obj)
    CLASS(CPUTime_), INTENT(INOUT) :: obj
    !! the `CPUTime_` object
  END SUBROUTINE obj_SetEndTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetTime@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-25
! summary:  Get the elapsed CPU time in seconds.
!
! This function returns `obj%t2 - obj%t1`.
!
! @note
! Call `SetStartTime` and `SetEndTime` first. Otherwise the result is
! undefined.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - elapsed CPU time in seconds
!
! Examples
!
! - [test 1](|classes|CPUTime/examples/GetTime_test_1.F90)
!
! See also: [[CPUTime_:GetWTime]]

INTERFACE
  MODULE FUNCTION obj_GetTime(obj) RESULT(ans)
    CLASS(CPUTime_), INTENT(IN) :: obj
    !! the `CPUTime_` object
    REAL(DFP) :: ans
    !! elapsed CPU time in seconds
  END FUNCTION obj_GetTime
END INTERFACE

!----------------------------------------------------------------------------
!                                                             getWTime@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-25
! summary:  Get the elapsed wall time in seconds (OpenMP only).
!
! This function returns `obj%wt2 - obj%wt1`.
! It exists only when the library is compiled with OpenMP.
!
! Returns:
!   ans : REAL(DFP) - elapsed wall time in seconds
!
! See also: [[CPUTime_:GetTime]]

!$ INTERFACE
!$ MODULE FUNCTION obj_GetWTime(obj) RESULT(ans)
!$  CLASS(CPUTime_), INTENT(IN) :: obj
!$  !! the `CPUTime_` object
!$  REAL(DFP) :: ans
!$  !! elapsed wall time in seconds
!$ END FUNCTION obj_GetWTime
!$ END INTERFACE

!----------------------------------------------------------------------------
!                                                               Display
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-25
! summary:  Display the start, end and elapsed times.
!
! This routine first prints `msg`. Then it prints the start time `t1`,
! the end time `t2` and the elapsed time `t2 - t1`.
! With OpenMP, it also prints the wall times `wt1`, `wt2` and `wt2 - wt1`.
!
! Examples
!
! - [test 1](|classes|CPUTime/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(CPUTime_), INTENT(IN) :: obj
    !! the `CPUTime_` object
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the times
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output; the default is set by `Display`
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetStringForKernelLog
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-25
! summary:  Get one line of a kernel log file.
!
! This function returns the fields of one log line, separated by commas.
! The fields are, in order:
!
! 1. `currentTimeStep`
! 2. `currentTime`
! 3. `moduleName`, in double quotes
! 4. `methodName`, in double quotes
! 5. the elapsed CPU time from `GetTime`
! 6. the elapsed wall time from `GetWTime` (OpenMP only)
!
! Call `GetHeaderForKernelLog` to get the matching header line.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the log line
!
! Examples
!
! - [test 1](|classes|CPUTime/examples/GetStringForKernelLog_test_1.F90)
!
! See also: [[CPUTime_:GetHeaderForKernelLog]]

INTERFACE
  MODULE FUNCTION obj_GetStringForKernelLog( &
    obj, currentTimeStep, currentTime, methodName, moduleName) RESULT(ans)
    CLASS(CPUTime_), INTENT(IN) :: obj
    !! the `CPUTime_` object
    INTEGER(I4B), INTENT(IN) :: currentTimeStep
    !! index of the current time step
    REAL(DFP), INTENT(IN) :: currentTime
    !! current simulation time
    CHARACTER(*), INTENT(IN) :: methodName
    !! name of the measured method
    CHARACTER(*), INTENT(IN) :: moduleName
    !! name of the module that holds the method
    CHARACTER(:), ALLOCATABLE :: ans
    !! the log line
  END FUNCTION obj_GetStringForKernelLog
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetHeaderForKernelLog
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Get the header for kernel log file.
!
! This function returns the column names of a kernel log file.
! The names are separated by commas, without spaces.
! The names are `currentTimeStep`, `currentTime`, `module`, `method`
! and `time`.
! With OpenMP, `wallTime` is added as the last name.
! So the header has as many columns as the lines from
! `GetStringForKernelLog`.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - the header line
!
! Examples
!
! - [test 1](|classes|CPUTime/examples/GetHeaderForKernelLog_test_1.F90)
!
! See also: [[CPUTime_:GetStringForKernelLog]]

INTERFACE
  MODULE FUNCTION obj_GetHeaderForKernelLog(obj) RESULT(ans)
    CLASS(CPUTime_), INTENT(IN) :: obj
    !! the `CPUTime_` object
    CHARACTER(:), ALLOCATABLE :: ans
    !! the header line
  END FUNCTION obj_GetHeaderForKernelLog
END INTERFACE

END MODULE CPUTime_Class
