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

MODULE NativeSerialEngine_Class
USE AbstractEngine_Class, ONLY: AbstractEngine_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: NativeSerialEngine_

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "NativeSerialEngine_Class"
#endif

!----------------------------------------------------------------------------
!                                                         NativeSerialEngine_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-08
! summary: Engine for linear algebra with the native serial solvers
!
! This engine runs linear algebra operations with the native EASIFEM
! code on one process. It needs no external library.
!
! The type adds no components. It only implements the deferred methods
! of [[AbstractEngine_]].

TYPE, EXTENDS(AbstractEngine_) :: NativeSerialEngine_

CONTAINS
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Prepares the engine for use
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Releases the engine
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Prints the engine name
END TYPE NativeSerialEngine_

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiates the native serial engine
!
! This routine does nothing for this engine, because it has no state
! to set up. You may call it more than once.
!
! Examples
!
! - [test 1](|classes|Engine/examples/Initiate_test_1.F90)
!
! See also: [[NativeSerialEngine_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj)
    CLASS(NativeSerialEngine_), INTENT(INOUT) :: obj
    !! the engine
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocates the native serial engine
!
! This routine does nothing for this engine, because it holds no
! resources. You may call it more than once.
!
! Examples
!
! - [test 1](|classes|Engine/examples/Initiate_test_1.F90)
!
! See also: [[NativeSerialEngine_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(NativeSerialEngine_), INTENT(INOUT) :: obj
    !! the engine
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Displays the native serial engine
!
! This routine writes two lines. The first line is `msg`. The second
! line is the name of the engine.
!
! Examples
!
! - [test 1](|classes|Engine/examples/Display_test_1.F90)

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(NativeSerialEngine_), INTENT(IN) :: obj
    !! the engine
    CHARACTER(*), INTENT(IN) :: msg
    !! message written before the engine name
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output file; default is the screen
  END SUBROUTINE obj_Display
END INTERFACE

END MODULE NativeSerialEngine_Class
