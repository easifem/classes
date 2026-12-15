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

MODULE EngineFactoryUtility
USE AbstractEngine_Class, ONLY: AbstractEngine_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

PRIVATE
PUBLIC :: EngineFactory

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "EngineFactoryUtility"
#endif

!----------------------------------------------------------------------------
!                                                              EngineFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Creates an engine from its name
!
! This function allocates a new engine and returns a pointer to it.
! The type of the engine depends on `engine`.
!
! - `"NATIVE_SERIAL"` gives a `NativeSerialEngine_`.
! - `"LIS_OMP"` gives a `LisOmpEngine_`.
!
! The name is not case sensitive. The function ignores trailing blanks.
! Use `TypeEngineOpt%native_serial` or `TypeEngineOpt%lis_omp`. The
! other names in [[EngineOpt_]] are reserved for future engines.
!
! @note
! The caller owns the pointer. Call `Initiate` before use. Call
! `DEALLOCATE` and then Fortran `DEALLOCATE` on the pointer at the end.
! @endnote
!
! @warning
! For any other name, `ans` is not allocated. A debug build raises an
! error. A release build gives no error, so check the name yourself.
! @endwarning
!
! @warning
! `"LIS_OMP"` needs a build with `USE_LIS`. Without it, the engine is a
! stub that does nothing. A debug build raises an error in this case.
! A release build gives no error.
! @endwarning
!
! Examples
!
! - [test 1](|classes|Engine/examples/EngineFactory_test_1.F90)
!   native serial engine
! - [test 2](|classes|Engine/examples/EngineFactory_test_2.F90)
!   LIS OMP engine
!
! See also: [[AbstractEngine_]], [[EngineOpt_]]

INTERFACE
  MODULE FUNCTION EngineFactory(engine) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, for example `TypeEngineOpt%native_serial`
    CLASS(AbstractEngine_), POINTER :: ans
    !! the new engine
  END FUNCTION EngineFactory
END INTERFACE

END MODULE EngineFactoryUtility
