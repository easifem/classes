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

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Factory of the single step semi discrete algorithms
!
! This module defines [[SDAlgorithm2Factory]]. It creates a child of
! [[AbstractSingleStepSDAlgorithm2_]] from the name of a method.

MODULE SDAlgorithm2FactoryUtility
USE AbstractSingleStepSDAlgorithm2_Class, ONLY: &
  AbstractSingleStepSDAlgorithm2_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE tomlf, ONLY: toml_table
IMPLICIT NONE
PRIVATE

PUBLIC :: SDAlgorithm2Factory

!----------------------------------------------------------------------------
!                                                        SDAlgorithm2Factory
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Creates an algorithm object, the method is read from a table
!
! Returns a pointer to a new object of a child of
! [[AbstractSingleStepSDAlgorithm2_]]. The method comes from the key
! `methodName` of `table`, the key that `ImportFromToml` reads. If the
! key is missing, the method is `"NEWM"`.
!
! The name is then handled as in [[SDAlgorithm2Factory2]], so for an
! unknown name the result is not associated. The function chooses no
! method: call `ImportFromToml` with the same table afterwards.
!
! @note
! The caller owns the returned pointer and must deallocate it.
! @endnote
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2Factory/examples/SDAlgorithm2Factory_test_1.F90)
! - [test 2](|classes|SDAlgorithm2Factory/examples/SDAlgorithm2Factory_test_3.F90)
!   a table with a method of [[SequentialSolveSDAlgorithm2_]]
!
! See also: [[SDAlgorithm2Factory2]]

INTERFACE SDAlgorithm2Factory
  MODULE FUNCTION SDAlgorithm2Factory1(table) RESULT(ans)
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table of the algorithm, with the optional key `methodName`
    CLASS(AbstractSingleStepSDAlgorithm2_), POINTER :: ans
    !! pointer to the new algorithm object
  END FUNCTION SDAlgorithm2Factory1
END INTERFACE SDAlgorithm2Factory

!----------------------------------------------------------------------------
!                                                        SDAlgorithm2Factory
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-26
! summary: Creates an algorithm object, the method is given by a name
!
! Returns a pointer to a new object of a child of
! [[AbstractSingleStepSDAlgorithm2_]]. The type depends on the method.
! The function reads the first four characters of `name` and ignores
! their case, as `ImportFromToml` does.
!
! - `"NEWM"`, `"TRAP"`, `"HHTA"`, `"GENA"`, `"GENE"`, `"COLL"` and
!   `"HOUB"` give a [[SingleSolveSDAlgorithm2_]] object.
! - The Bathe names `"BATH"`, `"GAMM"`, `"GBAT"`, `"BETA"`, `"BBAT"`,
!   `"RHOB"` and `"RBAT"`, the Runge-Kutta names `"SDIR"`, `"TRBD"` and
!   `"RK4"`, and `"BUTC"` give a [[SequentialSolveSDAlgorithm2_]]
!   object.
! - Any other name gives a result that is not associated, and raises an
!   error in debug builds. This includes a name shorter than four
!   characters, also an empty one, except `"RK4"`.
!
! The function chooses no method. Call a method routine of the type or
! `ImportFromToml` afterwards.
!
! @note
! The caller owns the returned pointer and must deallocate it.
! @endnote
!
! Examples
!
! - [test 1](|classes|SDAlgorithm2Factory/examples/SDAlgorithm2Factory_test_1.F90)
! - [test 2](|classes|SDAlgorithm2Factory/examples/SDAlgorithm2Factory_test_2.F90)
!   unknown and short names
! - [test 3](|classes|SDAlgorithm2Factory/examples/SDAlgorithm2Factory_test_3.F90)
!   the names of [[SequentialSolveSDAlgorithm2_]]
!
! See also: [[SDAlgorithm2Factory1]]

INTERFACE SDAlgorithm2Factory
  MODULE FUNCTION SDAlgorithm2Factory2(name) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: name
    !! name of the method, only its first four characters count;
    !! examples are `Newmark`, `GeneralizedAlpha` and `Houbolt`
    CLASS(AbstractSingleStepSDAlgorithm2_), POINTER :: ans
    !! pointer to the new algorithm object, not associated if `name`
    !! is unknown
  END FUNCTION SDAlgorithm2Factory2
END INTERFACE SDAlgorithm2Factory

END MODULE SDAlgorithm2FactoryUtility
