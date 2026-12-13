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

MODULE AbstractEngine_Class
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP, I4B, LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: AbstractEngine_

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractEngine_Class"
#endif

!----------------------------------------------------------------------------
!                                                           AbstractEngine_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-08
! summary: Abstract engine for linear algebra operations
!
! `AbstractEngine_` is the parent of all engines. An engine is the
! backend that performs linear algebra operations, such as the native
! serial code or the LIS library.
!
! The type has no components. It only fixes three methods that every
! engine must provide:
!
! - `Initiate` prepares the engine for use.
! - `DEALLOCATE` releases what the engine holds.
! - `Display` prints the engine information.
!
! Use [[EngineFactory]] to create an engine from its name.
!
! Examples
!
! - [test 1](|classes|Engine/examples/EngineFactory_test_1.F90)
!   native serial engine
! - [test 2](|classes|Engine/examples/EngineFactory_test_2.F90)
!   LIS OMP engine
!
! See also: [[EngineFactory]], [[EngineOpt_]]

TYPE, ABSTRACT :: AbstractEngine_

CONTAINS
  PROCEDURE(EmptyMethod), DEFERRED, PUBLIC, PASS(obj) :: Initiate
  !! Prepares the engine for use
  PROCEDURE(EmptyMethod), DEFERRED, PUBLIC, PASS(obj) :: DEALLOCATE
  !! Releases the resources of the engine
  PROCEDURE(DisplayInterface), DEFERRED, PUBLIC, PASS(obj) :: Display
  !! Prints a message and the engine name
END TYPE AbstractEngine_

!----------------------------------------------------------------------------
!                                                                EmptyMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Interface of `Initiate` and `DEALLOCATE` of an engine
!
! This is the interface of the deferred bindings `Initiate` and
! `DEALLOCATE` of [[AbstractEngine_]]. Both take only the engine.
!
! Examples
!
! - [test 1](|classes|Engine/examples/Initiate_test_1.F90)
!   `Initiate` and `DEALLOCATE` of the native serial engine
!
! See also: [[AbstractEngine_]]

ABSTRACT INTERFACE
  SUBROUTINE EmptyMethod(obj)
    IMPORT :: AbstractEngine_
    CLASS(AbstractEngine_), INTENT(INOUT) :: obj
    !! the engine
  END SUBROUTINE EmptyMethod
END INTERFACE

!----------------------------------------------------------------------------
!                                                            DisplayInterface
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Interface of `Display` of an engine
!
! This is the interface of the deferred binding `Display` of
! [[AbstractEngine_]]. It prints `msg` and then the engine information.
! If `unitno` is absent, the output goes to the screen.
!
! Examples
!
! - [test 1](|classes|Engine/examples/Display_test_1.F90)
!
! See also: [[AbstractEngine_]]

ABSTRACT INTERFACE
  SUBROUTINE DisplayInterface(obj, msg, unitno)
    IMPORT :: AbstractEngine_, I4B, LGT
    CLASS(AbstractEngine_), INTENT(IN) :: obj
    !! the engine
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the engine information
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output file; default is the screen
  END SUBROUTINE DisplayInterface
END INTERFACE

END MODULE AbstractEngine_Class
