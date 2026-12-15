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

MODULE LisOmpEngine_Class
USE AbstractEngine_Class, ONLY: AbstractEngine_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "LisOmpEngine_Class"
#endif

PUBLIC :: LisOmpEngine_

!----------------------------------------------------------------------------
!                                                               LisOmpEngine_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-08
! summary: Engine for linear algebra with the Lis library and OpenMP
!
! This engine runs linear algebra operations with the Lis library.
! It is meant for the shared-memory (OpenMP) build of Lis.
!
! Lis has one state for the whole program. All engines share it. The
! first engine that calls `Initiate` starts Lis. The last engine that
! calls `DEALLOCATE` stops it.
!
! @note
! Build `easifemClasses` with `USE_LIS` to use this engine. Without it,
! a stub replaces this module.
! @endnote
!
! @warning
! Do not copy an initiated engine with `=`. The copy is not counted as a
! new user of Lis. Declare another engine and call `Initiate` on it.
! @endwarning
!
! Changes:
!   - 2026-12-15: engines share one start and one stop of Lis (#880)

TYPE, EXTENDS(AbstractEngine_) :: LisOmpEngine_
  PRIVATE
  LOGICAL(LGT) :: isInitiated = .FALSE.
  !! true if this engine is counted as a user of Lis

CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Starts the Lis library if no other engine has started it
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Shuts down the Lis library if no other engine uses it
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Prints the engine name
END TYPE LisOmpEngine_

!----------------------------------------------------------------------------
!                                                            Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiates the Lis OpenMP engine
!
! This routine starts the Lis library with `lis_initialize`.
! Call it before any other Lis call.
!
! If another engine has already started Lis, the routine does not start
! it again. It only counts `obj` as a new user of Lis. A second call on
! the same engine does nothing.
!
! In debug builds, it raises an error if Lis reports a failure.
!
! Examples
!
! - [test 1](|classes|Engine/examples/EngineFactory_test_2.F90)
! - [test 2](|classes|Engine/examples/Initiate_test_2.F90)
!   two engines share Lis
!
! See also: [[LisOmpEngine_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj)
    CLASS(LisOmpEngine_), INTENT(INOUT) :: obj
    !! the engine
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocates the Lis OpenMP engine
!
! This routine shuts down the Lis library with `lis_finalize`.
! Call it after the last Lis call.
!
! If another initiated engine still uses Lis, the routine does not stop
! it. If `obj` is not initiated, the routine does nothing.
!
! In debug builds, it raises an error if Lis reports a failure.
!
! Examples
!
! - [test 1](|classes|Engine/examples/EngineFactory_test_2.F90)
! - [test 2](|classes|Engine/examples/Initiate_test_2.F90)
!   two engines share Lis
!
! See also: [[LisOmpEngine_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(LisOmpEngine_), INTENT(INOUT) :: obj
    !! the engine
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Displays the Lis OpenMP engine
!
! This routine writes two lines. The first line is `msg`. The second
! line is the name of the engine.

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(LisOmpEngine_), INTENT(IN) :: obj
    !! the engine
    CHARACTER(*), INTENT(IN) :: msg
    !! message written before the engine name
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output file; default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

END MODULE LisOmpEngine_Class
