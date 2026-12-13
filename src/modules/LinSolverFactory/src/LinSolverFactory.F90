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

!> author: Vikas Sharma, Ph. D.
! date: 2021-10-23
! summary: Factory that creates a linear solver for a given engine
!
! This module provides [[LinSolverFactory:LinearSolverFactory]].
! It allocates a linear solver object chosen by the name of the engine.

MODULE LinSolverFactory
USE AbstractLinSolver_Class, ONLY: AbstractLinSolver_
! USE LinSolver_Class
IMPLICIT NONE

PRIVATE

CHARACTER(*), PRIVATE, PARAMETER :: modName = "LinSolverFactory"

PUBLIC :: LinearSolverFactory

!----------------------------------------------------------------------------
!                                                         LinSolverFactory
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-26
! summary: Returns a new child of [[AbstractLinSolver_]] for an engine
!
! This function allocates a linear solver of the type that belongs
! to `engine` and returns a pointer to it.
!
! The supported values of `engine` are:
!
! - `"NATIVE_SERIAL"` allocates a `LinSolver_`.
! - `"LIS_OMP"` allocates a `LinSolverLis_`.
!
! For any other value, the function raises an error.
!
! The new solver is not initiated. Initiate it, for example with
! `ImportFromToml`.
!
! @note
! The caller owns the returned pointer. Deallocate it when you no
! longer need the solver.
! @endnote
!
! Returns:
!   ans : `CLASS(AbstractLinSolver_), POINTER` - the new solver
!
! Examples
!
! - [test](|classes|LinSolverFactory/examples/LinearSolverFactory_test_1.F90)
!
! See also: [[LinSolver_]], [[LinSolverLis_]]

INTERFACE
  MODULE FUNCTION LinearSolverFactory(engine) RESULT(Ans)
    CHARACTER(*), INTENT(IN) :: engine
    !! name of the engine, `"NATIVE_SERIAL"` or `"LIS_OMP"`
    CLASS(AbstractLinSolver_), POINTER :: ans
    !! pointer to the newly allocated solver
  END FUNCTION LinearSolverFactory
END INTERFACE

END MODULE LinSolverFactory
