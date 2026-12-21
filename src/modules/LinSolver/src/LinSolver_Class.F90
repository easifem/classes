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

!> authors: Vikas Sharma, Ph. D.
! date: 15 July 2021
! summary: Native linear solver

MODULE LinSolver_Class
USE AbstractLinSolver_Class, ONLY: AbstractLinSolver_
USE AbstractMatrixField_Class, ONLY: AbstractMatrixField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

PRIVATE

PUBLIC :: LinSolverInitiate
PUBLIC :: LinSolverDeallocate
PUBLIC :: LinSolverPointer_
PUBLIC :: LinSolver_
PUBLIC :: TypeLinSolver

CHARACTER(*), PARAMETER :: myengine = "NATIVE_SERIAL"
INTEGER(I4B), PARAMETER :: IPAR_LENGTH = 16
INTEGER(I4B), PARAMETER :: FPAR_LENGTH = 16

!----------------------------------------------------------------------------
!                                                                LinSolver_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Native serial linear solver for sparse matrices
!
! `LinSolver_` solves a sparse linear system `A x = b` on one process.
! It wraps the iterative Krylov solvers of the SPARSKIT library by
! Yousef Saad, and the direct solver SuperLU.
!
! `LinSolver_` extends [[AbstractLinSolver_]]. The parent holds the
! options: solver name, preconditioner, tolerances, maximum number of
! iterations and Krylov subspace size. The usual way to fill them is
! `ImportFromToml`.
!
! To solve a system, follow these steps.
!
! 1. Fill the options, for example with `ImportFromToml`. This also
!    calls `Initiate`.
! 2. Call `Set` with the matrix. It sizes the workspace.
! 3. Call `Solve` with the solution and the right-hand side.
!
! The solver names handled by `Solve` are `GMRES`, `CG`, `CGNR`, `BCG`,
! `DBCG`, `BCGSTAB`, `TFQMR`, `FOM`, `FGMRES`, `DQGMRES` and `SUPERLU`.
! In a debug build, `Set` raises an error for any other name.
!
! `SUPERLU` needs only the options `engine` and `solverName`. It ignores
! the options of the Krylov solvers, such as the tolerances and the
! preconditioner. It keeps the factors of the matrix for the next solve,
! see [[LinSolver_:SetFactored]].
!
! Changes:
!   - 2026-12-16: `SUPERLU` works through `Set` and `Solve`, and it
!     reuses the factors of the matrix, easifem/classes#670
!
! Reference: https://www-users.cs.umn.edu/~saad/software/SPARSKIT/
!
! See also: [[AbstractLinSolver_]], [[LinSolver_:Initiate]],
! [[LinSolver_:Set]], [[LinSolver_:Solve]]

TYPE, EXTENDS(AbstractLinSolver_) :: LinSolver_
  PRIVATE
  INTEGER(I4B) :: ipar(IPAR_LENGTH) = 0
  !! Integer parameters of the SPARSKIT solvers, such as the
  !! preconditioner side, the convergence test and the maximum
  !! number of iterations. `Initiate` fills them.
  REAL(DFP) :: fpar(FPAR_LENGTH) = 0.0_DFP
  !! Real parameters of the SPARSKIT solvers, such as the tolerances.
  !! `Initiate` fills them, and `Solve` writes the convergence data.
  REAL(DFP), ALLOCATABLE :: W(:)
  !! Workspace of the iterative solver. `Set` allocates it.
  !! Its size is zero for `SUPERLU`.
  LOGICAL(LGT) :: isFact = .FALSE.
  !! True if the SuperLU factors of the matrix are valid.
  !! Only `SUPERLU` uses it. The caller must reset it with `SetFactored`
  !! when the values of the matrix change.

CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate object
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate Data
  FINAL :: obj_Final
  !! Final

  ! SET:
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Set => obj_Set
  !! Set the matrix and preconditioning matrix
  PROCEDURE, PUBLIC, PASS(obj) :: SetFactored => obj_SetFactored
  !! Tell the solver whether the SuperLU factors are valid

  ! GET:
  ! @GetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IsFactored => obj_IsFactored
  !! True if the SuperLU factors are valid

  ! SOLVE:
  ! @SolveMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Solve => obj_solve
  !! Solve the system of linear equation

  ! IO:
  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the solver
END TYPE LinSolver_

!----------------------------------------------------------------------------
!                                                              TypeLinSolver
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Default `LinSolver_` constant
!
! `TypeLinSolver` is a `LinSolver_` object with its default component
! values. It is not initiated.

TYPE(LinSolver_), PARAMETER :: TypeLinSolver = LinSolver_()

!----------------------------------------------------------------------------
!                                                         LinSolverPointer_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Pointer wrapper around `LinSolver_`
!
! Use `LinSolverPointer_` to build arrays of pointers to `LinSolver_`
! objects.

TYPE :: LinSolverPointer_
  CLASS(LinSolver_), POINTER :: Ptr => NULL()
  !! Pointer to a `LinSolver_` object
END TYPE LinSolverPointer_

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-15
! summary: Initiate the linear solver
!
! Prepares the solver parameters from the options stored in `obj`.
! The options are the preconditioner, the convergence test, the Krylov
! subspace size, the maximum number of iterations and the tolerances.
!
! Fill the options first, for example with `ImportFromToml`, which
! calls `Initiate` for you. Without options, it uses the defaults.
!
! `Initiate` marks the object as initiated and clears the data of any
! earlier solve. `IsFactored` is false afterwards.
!
! It does not allocate the workspace. Call `Set` for that.
!
! `LinSolverInitiate` is a generic name for the same routine.
!
! Examples
!
! - [test 1](|classes|LinSolver/examples/Initiate_test_1.F90)
!
! See also: [[LinSolver_:Set]], [[LinSolver_:DEALLOCATE]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj)
    CLASS(LinSolver_), INTENT(INOUT) :: obj
    !! The linear solver to initiate
  END SUBROUTINE obj_Initiate
END INTERFACE

INTERFACE LinSolverInitiate
  MODULE PROCEDURE obj_Initiate
END INTERFACE LinSolverInitiate

!----------------------------------------------------------------------------
!                                             Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate the data of the linear solver
!
! Resets the options and the solver parameters, frees the workspace and
! detaches the matrix. Afterwards the object is not initiated, and
! `IsFactored` is false.
!
! The matrix itself is not deleted. The SuperLU factors belong to the
! matrix, so they stay until the matrix is deallocated.
!
! `LinSolverDeallocate` is a generic name for the same routine.
!
! Examples
!
! - [test 1](|classes|LinSolver/examples/Initiate_test_1.F90)
!
! See also: [[LinSolver_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(LinSolver_), INTENT(INOUT) :: obj
    !! The linear solver to deallocate
  END SUBROUTINE obj_Deallocate
END INTERFACE

INTERFACE LinSolverDeallocate
  MODULE PROCEDURE obj_Deallocate
END INTERFACE LinSolverDeallocate

!----------------------------------------------------------------------------
!                                                 Final@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Finalizer of the linear solver
!
! Runs when a `LinSolver_` object goes out of scope. It calls
! `DEALLOCATE`.
!
! See also: [[LinSolver_:DEALLOCATE]]

INTERFACE
  MODULE SUBROUTINE obj_final(obj)
    TYPE(LinSolver_), INTENT(INOUT) :: obj
    !! The linear solver to finalize
  END SUBROUTINE obj_final
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Set@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the matrix of the linear system
!
! Attaches the matrix `amat` to the solver and allocates the workspace.
! The workspace size depends on the solver name and on the matrix size.
! `SUPERLU` needs no workspace, so its size is zero.
!
! `IsFactored` is false after the call, so the next `Solve` with
! `SUPERLU` factors the matrix.
!
! In a debug build, `Set` raises an error if `LinSolver_` does not
! support the solver name. The message contains the name.
!
! The solver keeps a pointer to `amat`. It does not copy the matrix.
!
! @note
! Initiate the solver before calling `Set`. The workspace size depends
! on the options read by `Initiate`.
! @endnote
!
! @note
! `amat` must stay allocated while the solver uses it. It must hold
! its preconditioner when the options ask for one.
! @endnote
!
! Changes:
!   - 2026-12-16: accepts `SUPERLU`, easifem/classes#670. The error for
!     an unsupported solver contains its name, easifem/classes#1320
!
! Examples
!
! - [test 1](|classes|LinSolver/examples/Set_test_1.F90)
! - [test 2](|classes|LinSolver/examples/Set_test_2.F90)
!   with an unsupported solver name
!
! See also: [[LinSolver_:Initiate]], [[LinSolver_:Solve]]

INTERFACE
  MODULE SUBROUTINE obj_Set(obj, amat)
    CLASS(LinSolver_), INTENT(INOUT) :: obj
    !! The linear solver
    CLASS(AbstractMatrixField_), TARGET, INTENT(INOUT) :: amat
    !! The matrix `A` of the system `A x = b`. It must be square.
  END SUBROUTINE obj_Set
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetFactored@SetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-16
! summary: Tell the solver whether the SuperLU factors are valid
!
! `Solve` with `SUPERLU` factors the matrix and keeps the factors. The
! next `Solve` uses them again, which saves the factorization.
!
! Call this method with `.FALSE.` after each change of the matrix values,
! for example after assembly or after `ApplyDirichletBC`. The next
! `Solve` then factors the matrix again.
!
! The other solvers do not use this flag.
!
! @warning
! `Solve` does not see a change of the matrix values. Without this call
! it uses the old factors, and the solution belongs to the old matrix.
! @endwarning
!
! @note
! The factors belong to the matrix, not to the solver. Pass `.TRUE.` only
! if the matrix holds the factors of its present values.
! @endnote
!
! Examples
!
! - [test 3](|classes|LinSolver/examples/Solve_test_3.F90)
!
! See also: [[LinSolver_:IsFactored]], [[LinSolver_:Solve]]

INTERFACE
  MODULE SUBROUTINE obj_SetFactored(obj, isFactored)
    CLASS(LinSolver_), INTENT(INOUT) :: obj
    !! The linear solver
    LOGICAL(LGT), INTENT(IN) :: isFactored
    !! False if the values of the matrix changed
  END SUBROUTINE obj_SetFactored
END INTERFACE

!----------------------------------------------------------------------------
!                                                     IsFactored@GetMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-16
! summary: Check whether the SuperLU factors are valid
!
! If the result is true, the next `Solve` with `SUPERLU` uses the stored
! factors. Otherwise it factors the matrix.
!
! The result is true after a successful `Solve` with `SUPERLU`. It is
! false after `Initiate`, `Set`, `DEALLOCATE` and a failed `Solve`. It is
! always false for the other solvers, unless `SetFactored` changed it.
!
! Returns:
!   ans : LOGICAL(LGT) - true if the factors are valid
!
! Examples
!
! - [test 3](|classes|LinSolver/examples/Solve_test_3.F90)
!
! See also: [[LinSolver_:SetFactored]]

INTERFACE
  MODULE FUNCTION obj_IsFactored(obj) RESULT(ans)
    CLASS(LinSolver_), INTENT(IN) :: obj
    !! The linear solver
    LOGICAL(LGT) :: ans
    !! True if the factors are valid
  END FUNCTION obj_IsFactored
END INTERFACE

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-16
! summary: Display the linear solver
!
! Prints the state of the parent type. If the solver is initiated, it
! also prints `isFactored`.
!
! Examples
!
! - [test 3](|classes|LinSolver/examples/Solve_test_3.F90)
!
! See also: [[AbstractLinSolver_:Display]], [[LinSolver_:IsFactored]]

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(LinSolver_), INTENT(IN) :: obj
    !! The linear solver
    CHARACTER(*), INTENT(IN) :: msg
    !! Message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! Unit number of the output. The default is the screen.
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Solve@SolveMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-25
! summary: Solve the system of linear equations
!
! Solves `A x = b` for `sol`. The matrix `A` is the one given to `Set`.
! The method follows the solver name stored in the options.
!
! The iterative solvers start from the values in `sol`. Put the initial
! guess there before the call. On return, `sol` holds the solution.
!
! If the solver hits the iteration limit before convergence, `Solve` raises
! an error. Otherwise it stores the iteration count and the residual
! norms in the solver.
!
! `SUPERLU` is a direct solver and behaves as follows.
!
! 1. If `IsFactored` is false, it factors `A`. Otherwise it uses the
!    stored factors.
! 2. It stores the code of SuperLU in `ierr` and sets `iter` to 1. Read
!    them with `GetParam`. A code of 0 means success.
! 3. It sets `IsFactored` to true on success and to false on failure.
!
! A failure of `SUPERLU` does not stop the program. For example, `ierr` is
! positive for a singular matrix, and `sol` is then not valid. `SUPERLU`
! prints its statistics only if `verbosity` is positive.
!
! @note
! Call `Initiate` and `Set` before `Solve`.
! @endnote
!
! @note
! With `SUPERLU`, `A` must be a `MatrixField_`. Call `SetFactored` with
! `.FALSE.` after each change of the values of `A`.
! @endnote
!
! Changes:
!   - 2026-12-16: `SUPERLU` reuses the factors, sets `ierr` and `iter`,
!     and does not print statistics by default, easifem/classes#670
!   - 2026-12-21: Use the solvers of the `Sparsekit` module of easifemBase
!
! Examples
!
! - [test 1](|classes|LinSolver/examples/Solve_test_1.F90)
!   with CG
! - [test 2](|classes|LinSolver/examples/Solve_test_2.F90)
!   with GMRES, BICGSTAB and TFQMR
! - [test 3](|classes|LinSolver/examples/Solve_test_3.F90)
!   with SUPERLU
! - [test 4](|classes|LinSolver/examples/Solve_test_4.F90)
!   with CGNR, BICG, DBICG, FOM, FGMRES and DQGMRES
!
! See also: [[LinSolver_:Set]], [[LinSolver_:SetFactored]]

INTERFACE
  MODULE SUBROUTINE obj_Solve(obj, sol, rhs)
    CLASS(LinSolver_), INTENT(INOUT) :: obj
    !! The linear solver
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: sol
    !! The solution `x`. On entry it holds the initial guess.
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: rhs
    !! The right-hand side `b`
  END SUBROUTINE obj_Solve
END INTERFACE

END MODULE LinSolver_Class
