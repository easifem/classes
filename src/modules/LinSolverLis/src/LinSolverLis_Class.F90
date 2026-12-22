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
! date: 2023-03-15
! summary: Linear solver based on the LIS library
!
! This module defines [[LinSolverLis_]], a linear solver that calls the
! LIS library. It works with matrices and vectors that use the
! `"LIS_OMP"` engine.
!
! The solver reads its options, such as method, preconditioner and
! tolerance, from the options of its parent class [[LinSolver_]].

MODULE LinSolverLis_Class
USE AbstractMatrixField_Class, ONLY: AbstractMatrixField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: LGT
USE LinSolver_Class, ONLY: LinSolver_
IMPLICIT NONE

PRIVATE

PUBLIC :: LinSolverLis_
PUBLIC :: TypeLinSolverLis
PUBLIC :: LinSolverLisPointer_

!----------------------------------------------------------------------------
!                                                               LinSolver_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-03-15
! summary: Linear solver based on the LIS library
!
! `LinSolverLis_` extends [[LinSolver_]]. It holds a handle to a LIS
! solver object. `Initiate` creates the handle and `DEALLOCATE`
! destroys it.
!
! Use it in this order:
!
! 1. Set the options, for example with `ImportFromToml`.
! 2. Call `Initiate` to create the LIS solver.
! 3. Call `Set` to give the matrix.
! 4. Call `Solve` to solve the system.
!
! @note
! Start the LIS library before you initiate the solver.
! @endnote
!
! Examples
!
! - [test 1](|classes|LinSolverLis/examples/Initiate_test_1.F90)
! - [test 2](|classes|LinSolverLis/examples/Set_test_1.F90)
! - [test 3](|classes|LinSolverLis/examples/Solve_test_1.F90)

TYPE, EXTENDS(LinSolver_) :: LinSolverLis_
  PRIVATE
  INTEGER(INT64) :: lis_solver = 0
  !! Handle of the LIS solver object. It is 0 when no solver exists.

CONTAINS
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Creates the LIS solver from the options
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Destroys the LIS solver and clears the data
  FINAL :: obj_final
  !! Finalizer, calls `DEALLOCATE`

  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Set => obj_Set
  !! Gives the matrix to the solver

  ! @SolveMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Solve => obj_solve
  !! Solves the system of linear equations
END TYPE LinSolverLis_

!----------------------------------------------------------------------------
!                                                              TypeLinSolver
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Constant of type [[LinSolverLis_]]
!
! It is a `LinSolverLis_` object with default values.

TYPE(LinSolverLis_), PARAMETER :: TypeLinSolverLis = LinSolverLis_()

!----------------------------------------------------------------------------
!                                                        LinSolverLisPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer to a [[LinSolverLis_]] object
!
! Use it to build arrays of pointers to LIS solvers.

TYPE :: LinSolverLisPointer_
  CLASS(LinSolverLis_), POINTER :: Ptr => NULL()
  !! Pointer to the solver
END TYPE LinSolverLisPointer_

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-15
! summary: Creates the LIS linear solver
!
! Creates the LIS solver object from the options stored in `obj`.
! Set the options before you call it, for example with `ImportFromToml`.
!
! The options give the solver method and the preconditioner. They also
! give the stopping rules, such as the maximum number of iterations and
! the relative tolerance. A second call destroys the old LIS solver and
! creates a new one.
!
! These options have a special meaning for LIS:
!
!- `verbosity` is the print level of LIS. 0 prints nothing, 1 keeps the
!  residuals in memory, 2 prints them, and 3 does both.
!- `relativeToRHS` compares the residual with the right hand side. LIS
!  cannot do this for `TFQMR`, `GMRES`, `JACOBI`, `GS`, `SOR`, `FGMRES` and
!  `MINRES`. They compare with the initial residual, which is the same if
!  `initx_zeros` is true. Debug builds raise an error if it is false.
!- The preconditioners `ILU` and `ILUK` use the fill level `fill`, and
!  `ILU0` uses the level 0. LIS never swaps columns, so `ILUTP` is the same
!  as `ILUT`. Both use only `droptol`. LIS has no `ILUD` and `ILUDP`.
!
! @note
! Start the LIS library before you call `Initiate`.
! @endnote
!
! Changes:
!   - 2026-12-21: `relativeToRHS` works with all solvers,
!     easifem/classes#1328
!   - 2026-12-21: Accepts `ILUT`, `ILUTP`, `ILU0` and `ILUK`, and destroys
!     the LIS solver of an earlier call, easifem/classes#1326
!   - 2026-12-21: `verbosity` sets the print level, easifem/classes#1325
!   - 2026-12-21: Passes the option `unsym` of `SAAMG`,
!     easifem/classes#1323
!
! Examples
!
! - [test 1](|classes|LinSolverLis/examples/Initiate_test_1.F90)
!
! See also: [[LinSolverLis_:Set]], [[LinSolverLis_:Solve]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj)
    CLASS(LinSolverLis_), INTENT(INOUT) :: obj
    !! The solver. On exit it holds a LIS solver object.
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Destroys the LIS solver and clears the data
!
! Destroys the LIS solver object, if one exists. Then it clears the
! data of the parent class.
!
! Examples
!
! - [test 1](|classes|LinSolverLis/examples/Initiate_test_1.F90)
!
! See also: [[LinSolverLis_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(LinSolverLis_), INTENT(INOUT) :: obj
    !! The solver to clear
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of [[LinSolverLis_]]
!
! Destroys the LIS solver when the object goes out of scope.
! It calls `DEALLOCATE`.
!
! See also: [[LinSolverLis_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Final(obj)
    TYPE(LinSolverLis_), INTENT(INOUT) :: obj
    !! The solver to finalize
  END SUBROUTINE obj_Final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Gives the matrix to the solver
!
! Stores a pointer to `Amat` in the solver. It also copies the number
! of rows and columns of `Amat` to the options of the solver.
!
! @note
! `Amat` must use the `"LIS_OMP"` engine. Debug builds check this.
! @endnote
!
! Examples
!
! - [test 1](|classes|LinSolverLis/examples/Set_test_1.F90)
!
! See also: [[LinSolverLis_:Solve]]

INTERFACE
  MODULE SUBROUTINE obj_Set(obj, Amat)
    CLASS(LinSolverLis_), INTENT(INOUT) :: obj
    !! The solver
    CLASS(AbstractMatrixField_), TARGET, INTENT(INOUT) :: Amat
    !! The matrix of the system. The solver keeps a pointer to it.
  END SUBROUTINE obj_Set
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Solve@SolveMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-25
! summary: Solves the system of linear equations
!
! Solves `Amat * sol = rhs`, where `Amat` is the matrix given to `Set`.
! The solution is stored in `sol`.
!
! On entry, `sol` can hold an initial guess. The option `initx_zeros`
! tells the solver to start from zero instead.
!
! @note
! Call `Initiate` and `Set` before `Solve`.
! The matrix, `sol` and `rhs` must use the LIS engine.
! @endnote
!
! `Solve` stores the return code in `ierr`, the number of iterations in
! `iter` and the residual norm of LIS in `normRes`. Read them with
! `GetParam`. LIS divides the residual norm by the norm that its
! convergence test uses. `Solve` stores the values also after a failure,
! and `sol` then holds the last iterate.
!
! If the solver fails, `Solve` raises an error. If you give the argument
! `ierr`, it raises no error and returns the code. The main codes are as
! follows.
!
!- `0` : success
!- `1` : an option of LIS is not valid
!- `2` : the method broke down
!- `3` : there is not enough memory
!- `4` : the iteration limit is reached
!
! Changes:
!   - 2026-12-22: Added the argument `ierr`. `Solve` stores `ierr`, `iter`
!     and `normRes`, and raises an error if LIS does not converge,
!     easifem/classes#1324
!
! Examples
!
! - [test 1](|classes|LinSolverLis/examples/Solve_test_1.F90)
! - [test 2](|classes|LinSolverLis/examples/Solve_test_2.F90)
!   with more solvers and preconditioners
! - [test 3](|classes|LinSolverLis/examples/Solve_test_3.F90)
!   with the iteration limit
!
! See also: [[LinSolverLis_:Initiate]], [[LinSolverLis_:Set]]

INTERFACE
  MODULE SUBROUTINE obj_Solve(obj, sol, rhs, ierr)
    CLASS(LinSolverLis_), INTENT(INOUT) :: obj
    !! The solver
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: sol
    !! The unknown field. It holds the initial guess on entry and the
    !! solution on exit.
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: rhs
    !! The right-hand side field
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ierr
    !! The return code, 0 on success. If it is present, a failure raises
    !! no error.
  END SUBROUTINE obj_Solve
END INTERFACE

END MODULE LinSolverLis_Class
