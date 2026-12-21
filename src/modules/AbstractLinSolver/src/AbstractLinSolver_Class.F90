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
! date: 2021-07-16
! summary: Abstract class for solving a system of linear equations
!
! This module defines `AbstractLinSolver_`, the parent type of the
! linear solvers, and `AbstractLinSolverPointer_`, a pointer to it.
! The generic interfaces `AbstractLinSolverInitiate`,
! `AbstractLinSolverDeallocate` and `AbstractLinSolverDisplay` act on the
! data of the parent type only.

MODULE AbstractLinSolver_Class
USE AbstractMatrixField_Class, ONLY: AbstractMatrixField_
USE AbstractNodeField_Class, ONLY: AbstractNodeField_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_

IMPLICIT NONE

PRIVATE

PUBLIC :: AbstractLinSolverImport
PUBLIC :: AbstractLinSolverDisplay
PUBLIC :: AbstractLinSolverPointer_
PUBLIC :: AbstractLinSolver_
PUBLIC :: AbstractLinSolverExport
PUBLIC :: AbstractLinSolverDeallocate
PUBLIC :: AbstractLinSolverInitiate
PUBLIC :: AbstractLinSolverImportFromToml

!----------------------------------------------------------------------------
!                                                        AbstractLinSolver_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Abstract class for solving a system of linear equations
!
! `AbstractLinSolver_` is the parent of all linear solvers.
! It stores the solver state: the options, the tolerance, the error
! values and a pointer to the matrix.
! Child classes add the solver engine and implement `Set` and `Solve`.
!
! @note
! This class is an interface between `EASIFEM` and other open-source
! linear solver libraries.
! @endnote

TYPE, ABSTRACT :: AbstractLinSolver_
  LOGICAL(LGT) :: isInit = .FALSE.
  !! true if the solver is initiated
  INTEGER(I4B) :: ierr = 0
  !! error code returned by the solver
  INTEGER(I4B) :: iter = 0
  !! number of iterations of the last solve. The Sparsekit solvers of
  !! `LinSolver_` count matrix-vector products.
  INTEGER(I4B) :: verbosity = 0
  !! verbosity level for monitoring the solver
  REAL(DFP) :: tol = 0.0_DFP
  !! tolerance for the convergence test
  REAL(DFP) :: normRes = 0.0_DFP
  !! norm of the residual
  REAL(DFP) :: error0 = 0.0_DFP
  !! initial error in the residual or the solution
  REAL(DFP) :: ERROR = 0.0_DFP
  !! final error in the residual or the solution
  TYPE(LinSolverOpt_) :: opt
  !! options of the linear solver
  CLASS(AbstractMatrixField_), POINTER :: amat => NULL()
  !! pointer to the matrix, a child of [[AbstractMatrixField_]]

CONTAINS
  PRIVATE

  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! initiates the solver
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! deallocates the data of the solver

  ! @SetMethods
  PROCEDURE(obj_Set), PUBLIC, DEFERRED, PASS(obj) :: Set
  !! sets the matrix (deferred)
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! sets the parameters of the solver

  ! @GetMethods
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: IsInitiated => &
    obj_IsInitiated
  !! returns true if the solver is initiated
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: GetMatrixPointer => &
    obj_GetMatrixPointer
  !! returns a pointer to the matrix
  PROCEDURE, PUBLIC, PASS(obj) :: GetParam => obj_GetParam
  !! gets the parameters of the solver
  PROCEDURE(obj_solve), PUBLIC, DEFERRED, PASS(obj) :: Solve
  !! solves the system of linear equations (deferred)

  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_display
  !! displays the solver

  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! initiates the solver from an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! writes the solver to an HDF5 file

  ! @TomlMethods
  PROCEDURE, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  PROCEDURE, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, ImportFromToml2
  !! initiates the solver from a toml table or file
END TYPE AbstractLinSolver_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Holds a pointer to a linear solver
!
! Use this type to build arrays of pointers to [[AbstractLinSolver_]].

TYPE :: AbstractLinSolverPointer_
  CLASS(AbstractLinSolver_), POINTER :: ptr => NULL()
  !! pointer to the linear solver
END TYPE AbstractLinSolverPointer_

!----------------------------------------------------------------------------
!                                                 Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-15
! summary: Initiates the linear solver
!
! Marks `obj` as initiated.
! It sets `ierr`, `iter`, `tol`, `normRes`, `error0` and `ERROR` to zero.
! It nullifies `amat`.
! It leaves `verbosity` and the options `opt` unchanged.
!
! Examples
!
! - [test 1](|classes|AbstractLinSolver/examples/Initiate_test_1.F90)
!
! See also: [[AbstractLinSolver_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate(obj)
    CLASS(AbstractLinSolver_), INTENT(INOUT) :: obj
    !! the linear solver
  END SUBROUTINE obj_Initiate
END INTERFACE

INTERFACE AbstractLinSolverInitiate
  MODULE PROCEDURE obj_Initiate
END INTERFACE AbstractLinSolverInitiate

!----------------------------------------------------------------------------
!                                                                       Set
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-15
! summary:  Sets the matrix of the linear solver
!
! Deferred. Each child class gives the solver the matrix `amat` to
! solve with.
!
! See also: [[AbstractLinSolver_:Solve]]

ABSTRACT INTERFACE
  SUBROUTINE obj_Set(obj, amat)
    IMPORT :: AbstractLinSolver_, AbstractMatrixField_
    CLASS(AbstractLinSolver_), INTENT(INOUT) :: obj
    !! the linear solver
    CLASS(AbstractMatrixField_), TARGET, INTENT(INOUT) :: amat
    !! the matrix of the linear system
  END SUBROUTINE obj_Set
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     Solve
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-15
! summary: Solves the system of linear equations
!
! Deferred. Each child class solves `A sol = rhs` for `sol`.
! `A` is the matrix given by `Set`.
!
! If the solver fails, for example because it reaches `maxIter`, `Solve`
! raises an error. If you give the argument `ierr`, it raises no error and
! returns the code in `ierr`. The code is 0 on success. The other codes
! depend on the class.
!
! @note
! Call `Set` before `Solve`, so that the solver has a matrix.
! @endnote
!
! Changes:
!   - 2026-12-22: Added `ierr`, easifem/classes#672
!
! See also: [[AbstractLinSolver_:Set]]

ABSTRACT INTERFACE
  SUBROUTINE obj_Solve(obj, sol, rhs, ierr)
    IMPORT :: AbstractLinSolver_, AbstractNodeField_, I4B
    CLASS(AbstractLinSolver_), INTENT(INOUT) :: obj
    !! the linear solver
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: sol
    !! solution field
    CLASS(AbstractNodeField_), TARGET, INTENT(INOUT) :: rhs
    !! right-hand side field
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ierr
    !! 0 if the solver succeeds. If it is present, a failure raises no
    !! error.
  END SUBROUTINE obj_Solve
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-15
! summary: Displays the linear solver
!
! Prints `msg`, then the state of `obj`.
! If `obj` is not initiated, it prints only the value of `isInitiated`.
! Otherwise it prints the options, the verbosity, the error code, the
! iteration number, the tolerance and the errors.
! It also reports whether `obj%amat` is associated.
! If so, it displays the matrix too.
!
! Examples
!
! - [test 1](|classes|AbstractLinSolver/examples/Display_test_1.F90)

INTERFACE AbstractLinSolverDisplay
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(AbstractLinSolver_), INTENT(IN) :: obj
    !! the linear solver
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the content
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: Unitno
    !! unit number of the output; the default is the screen
  END SUBROUTINE obj_Display
END INTERFACE AbstractLinSolverDisplay

!----------------------------------------------------------------------------
!                                                   Import@ImportHDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-25
! summary: Imports the linear solver from an HDF5 file
!
! Reads the options and the verbosity that [[AbstractLinSolver_:Export]]
! has written to `group`. It first deallocates `obj`, so earlier settings
! disappear. Then it initiates `obj` with the values read.
!
! An option that is missing in the file keeps its default value.
! Call `Set` afterwards to give the solver its matrix.
!
! Changes:
!   - 2026-12-21: Implemented
!
! Examples
!
! - [test 1](|classes|AbstractLinSolver/examples/Export_test_1.F90)
!
! See also: [[LinSolverOpt_:Import]]

INTERFACE AbstractLinSolverImport
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(AbstractLinSolver_), INTENT(INOUT) :: obj
    !! the linear solver
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! the HDF5 file to read from
    CHARACTER(*), INTENT(IN) :: group
    !! the path of the HDF5 group that holds the data
  END SUBROUTINE obj_Import
END INTERFACE AbstractLinSolverImport

!----------------------------------------------------------------------------
!                                         ImportFromToml@ImportTomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiates the linear solver from a TOML table
!
! This routine reads the solver options from `table`.
! It first deallocates `obj`, so earlier settings disappear.
! Then it initiates `obj` with the values read.
!
! The table holds the keys of [[LinSolverOpt_]].
! It can also hold the key `verbosity`, an integer.
! The default of `verbosity` is 0.
!
! Examples
!
! - [test 1](|classes|AbstractLinSolver/examples/ImportFromToml_test_1.F90)
!   reads a table node
!
! See also: [[AbstractLinSolver_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(AbstractLinSolver_), INTENT(INOUT) :: obj
    !! the linear solver
    TYPE(toml_table), INTENT(INOUT) :: table
    !! the TOML table that holds the solver options
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

INTERFACE AbstractLinSolverImportFromToml
  MODULE PROCEDURE obj_ImportFromToml1
END INTERFACE AbstractLinSolverImportFromToml

!----------------------------------------------------------------------------
!                                           ImportFromToml@ImportTomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary:  Initiates the linear solver from a TOML file
!
! This routine reads a TOML file and finds the table named `tomlName`.
! It then initiates `obj` from that table.
!
! Give the file as `afile` or as `filename`.
!
! Changes:
!   - 2026-12-21: `printToml` prints the table
!
! Examples
!
! - [test 1](|classes|AbstractLinSolver/examples/ImportFromToml_test_1.F90)
!   reads a file by name
!
! See also: [[AbstractLinSolver_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename, &
                                        printToml)
    CLASS(AbstractLinSolver_), INTENT(INOUT) :: obj
    !! the linear solver
    CHARACTER(*), INTENT(IN) :: tomlName
    !! the name of the table that holds the solver options
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! the TOML file, already opened
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! the name of the TOML file
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
    !! if true, print the table; default false
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

INTERFACE AbstractLinSolverImportFromToml
  MODULE PROCEDURE obj_ImportFromToml2
END INTERFACE AbstractLinSolverImportFromToml

!----------------------------------------------------------------------------
!                                                   Export@ExportHDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-08-25
! summary: Exports the linear solver to an HDF5 file
!
! Writes the options of the solver to `group/LinSolverOptR0/opt` and the
! verbosity to `group/IntR0/verbosity`.
!
! The matrix, the preconditioner and the results of the last solve are
! not written.
!
! Changes:
!   - 2026-12-21: Implemented
!
! Examples
!
! - [test 1](|classes|AbstractLinSolver/examples/Export_test_1.F90)
!
! See also: [[LinSolverOpt_:Export]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(AbstractLinSolver_), INTENT(IN) :: obj
    !! the linear solver
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! the HDF5 file to write to
    CHARACTER(*), INTENT(IN) :: group
    !! the path of the HDF5 group that receives the data
  END SUBROUTINE obj_Export
END INTERFACE

INTERFACE AbstractLinSolverExport
  MODULE PROCEDURE obj_Export
END INTERFACE AbstractLinSolverExport

!----------------------------------------------------------------------------
!                                                       Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-15
! summary: Deallocates the linear solver
!
! Resets the options and all the counters, tolerances and errors of `obj`.
! It nullifies `obj%amat`.
! The matrix itself is not deallocated.
! After the call, `obj` is not initiated.
!
! Examples
!
! - [test 1](|classes|AbstractLinSolver/examples/Initiate_test_1.F90)
!
! See also: [[AbstractLinSolver_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(AbstractLinSolver_), INTENT(INOUT) :: obj
    !! the linear solver
  END SUBROUTINE obj_Deallocate
END INTERFACE

INTERFACE AbstractLinSolverDeallocate
  MODULE PROCEDURE obj_Deallocate
END INTERFACE AbstractLinSolverDeallocate

!----------------------------------------------------------------------------
!                                                         SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Sets the parameters of the linear solver
!
! This routine sets the arguments you give.
! Other parameters keep their values.
!
! The run data are `isInitiated`, `ierr`, `iter`, `tol`, `normRes`,
! `error0`, `ERROR`, `verbosity` and `amat`.
! The solver stores them itself.
! `amat` is a pointer to the matrix, so the matrix must have the
! `TARGET` attribute.
!
! All other arguments are options.
! The routine hands them to the option object `obj%opt`, of type
! [[LinSolverOpt_]].
!
! Changes:
!   - 2026-12-21: Removed `res`, no solver used it. Added `verbosity`
!
! Examples
!
! - [test 1](|classes|AbstractLinSolver/examples/SetParam_test_1.F90)
!
! See also: [[AbstractLinSolver_:GetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetParam( &
    obj, isInitiated, engine, solverName, ierr, preconditionOption, iter, &
    maxIter, atol, rtol, tol, normRes, error0, ERROR, convergenceIn, &
    convergenceType, relativeToRHS, krylovSubspaceSize, globalNumRow, &
    globalNumColumn, localNumRow, localNumColumn, scale, initx_zeros, &
    bicgstab_ell, sor_omega, p_name, p_ilu_lfil, p_ilu_mbloc, p_ilu_droptol, &
    p_ilu_permtol, p_ilu_alpha, p_ilu_fill, p_ssor_omega, p_hybrid_i, &
    p_hybrid_maxiter, p_hybrid_tol, p_hybrid_omega, p_hybrid_ell, &
    p_hybrid_restart, p_is_alpha, p_is_m, p_sainv_drop, p_saamg_unsym, &
    p_saamg_theta, p_iluc_drop, p_iluc_rate, p_adds, p_adds_iter, &
    verbosity, amat)
    CLASS(AbstractLinSolver_), INTENT(INOUT) :: obj
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isInitiated
    !! is object initiated?
    CHARACTER(*), OPTIONAL, INTENT(IN) :: engine
    !! Name of the engine
    !! NATIVE-SERIAL ! NATIVE-OMP ! NATIVE-ACC ! NATIVE-MPI ! PETSC
    !! LIS-OMP ! LIS-MPI
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: solverName
    !! Solver name
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ierr
    !! Error code returned by the solver
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: preconditionOption
    !! Preconditioner option. It is one of `NO_PRECONDITION`,
    !! `LEFT_PRECONDITION`, `RIGHT_PRECONDITION` and
    !! `LEFT_RIGHT_PRECONDITON`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: iter
    !! Current iteration number
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! Maximum iteration number
    REAL(DFP), OPTIONAL, INTENT(IN) :: atol
    !! absolute tolerance
    REAL(DFP), OPTIONAL, INTENT(IN) :: rtol
    !! relative tolerance
    REAL(DFP), OPTIONAL, INTENT(IN) :: tol
    !! Tolerance for testing convergence
    REAL(DFP), OPTIONAL, INTENT(IN) :: normRes
    !! norm Residual
    REAL(DFP), OPTIONAL, INTENT(IN) :: error0
    !! initial error res or sol
    REAL(DFP), OPTIONAL, INTENT(IN) :: ERROR
    !! final error in res of sol
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: convergenceIn
    !! convergence in residual or solution
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: convergenceType
    !! relative/ absolute convergence
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: relativeToRHS
    !! For relative convergence, if true, the convergence test is
    !! relative to the right hand side.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: krylovSubspaceSize
    !! Useful for GMRES type algorithm
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalNumRow, globalNumColumn
    !! Size of the global problem;
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: localNumRow, localNumColumn
    !! Size of the problem on a single process
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! Diagonal scaling of the system, used by LIS.
    !! `scale_none`: no scaling.
    !! `scale_jacobi`: Jacobi scaling, inv(D)Ax = inv(D)b.
    !! `scale_symm_diag`: symmetric scaling,
    !! sqrt(inv(D)) A sqrt(inv(D)) x = sqrt(inv(D))b.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: bicgstab_ell
    !! Needed for solver BiCGSTABL
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_ilu_lfil
    !! Sparsekit, ilu
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_ilu_mbloc
    !! Sparsekit, ilu
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_ilu_fill
    !! ILU, fill-in
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_hybrid_i
    !! Hybrid, the linear solver, for example, SSOR, GMRES,
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_hybrid_maxiter
    !! Hybrid, maximum number of iterations
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_hybrid_ell
    !!Hybrid, The degree l of the BiCGSTAB(l)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_hybrid_restart
    !! Hybrid, The restart value of GMRES and Orthomin
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_is_m
    !! I+S, The parameter m of $I + \alpha {S}^{m}$
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_adds_iter
    !! default value is 1
    !! ILUT Additive Schwarz number of iteration
    REAL(DFP), OPTIONAL, INTENT(IN) :: sor_omega
    !! The relaxation coefficient
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_name
    !! Name code of the preconditioner.
    !! Give it when `preconditionOption` is not `NO_PRECONDITION`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_is_alpha
    !! I+S, The parameter alpha of $I + \alpha {S}^{m}$
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_ilu_droptol
    !! Sparsekit, ilu
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_ilu_permtol
    !! Sparsekit, ilu
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_ilu_alpha
    !! Sparsekit, ilu, alpha
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_ssor_omega
    !! The relaxation coefficient omega in (0.0, 2.0)
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_hybrid_tol
    !! Hybrid, convergence tolerance
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_hybrid_omega
    !! Hybrid, The relaxation coefficient omega of the SOR
    !! omega should be in (0.0, 2.0)
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_sainv_drop
    !! SA-AMG, The drop criteria
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_saamg_theta
    !! SA-AMG, The drop criteria
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: p_saamg_unsym
    !! SA-AMG, Select the unsymmetric version
    !! The matrix structure must be symmetric
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_iluc_drop
    !! Crout ILU, default is 0.05, The drop criteria
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_iluc_rate
    !! Crout ILU, The ratio of the maximum fill-in
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: initx_zeros
    !! If true, the initial guess of the solution is zero.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: p_adds
    !! ilut Additive Schwarz, default is true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: verbosity
    !! Verbosity level, 0 means no output
    CLASS(AbstractMatrixField_), OPTIONAL, TARGET, INTENT(IN) :: amat
    !! Pointer to child of [[AbstractMatrixField_]]
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                   IsInitiated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-19
! summary: Returns true if the linear solver is initiated
!
! Returns the value of `obj%isInit`.
!
! Examples
!
! - [test 1](|classes|AbstractLinSolver/examples/Initiate_test_1.F90)
!
! See also: [[AbstractLinSolver_:Initiate]]

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(AbstractLinSolver_), INTENT(in) :: obj
    !! the linear solver
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` is initiated
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                GetMatrixPointer@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-21
! summary: Returns a pointer to the matrix of the linear solver
!
! Returns a pointer to `obj%amat`.
! The pointer is not associated if no matrix has been set.
!
! Examples
!
! - [test 1](|classes|AbstractLinSolver/examples/Initiate_test_1.F90)
!
! See also: [[AbstractLinSolver_:Set]]

INTERFACE
  MODULE FUNCTION obj_GetMatrixPointer(obj) RESULT(ans)
    CLASS(AbstractLinSolver_), INTENT(in) :: obj
    !! the linear solver
    CLASS(AbstractMatrixField_), POINTER :: ans
    !! pointer to the matrix, null if no matrix is set
  END FUNCTION obj_GetMatrixPointer
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetParam@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary:  Gets the parameters of the linear solver
!
! This routine returns the arguments you give.
!
! The run data are `isInitiated`, `ierr`, `iter`, `tol`, `normRes`,
! `error0`, `ERROR`, `verbosity` and `amat`.
! The option arguments come from `obj%opt`, of type [[LinSolverOpt_]].
!
! `amat` returns a pointer to the matrix of the solver.
!
! @note
! `iter` is the number of iterations of the last solve. For the
! Sparsekit solvers of `LinSolver_` it is the number of matrix-vector
! products, and `maxIter` limits the same number. Some methods, such as
! BiCG, need two products in each iteration.
! @endnote
!
! Changes:
!   - 2026-12-21: Removed `res`, no solver filled it. Added `verbosity`
!
! Examples
!
! - [test 1](|classes|AbstractLinSolver/examples/GetParam_test_1.F90)
!
! See also: [[AbstractLinSolver_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_GetParam( &
    obj, isInitiated, engine, solverName, ierr, preconditionOption, iter, &
    maxIter, atol, rtol, tol, normRes, error0, ERROR, convergenceIn, &
    convergenceType, relativeToRHS, krylovSubspaceSize, globalNumRow, &
    globalNumColumn, localNumRow, localNumColumn, scale, initx_zeros, &
    bicgstab_ell, sor_omega, p_name, p_ilu_lfil, p_ilu_mbloc, p_ilu_droptol, &
    p_ilu_permtol, p_ilu_alpha, p_ilu_fill, p_ssor_omega, p_hybrid_i, &
    p_hybrid_maxiter, p_hybrid_tol, p_hybrid_omega, p_hybrid_ell, &
    p_hybrid_restart, p_is_alpha, p_is_m, p_sainv_drop, p_saamg_unsym, &
    p_saamg_theta, p_iluc_drop, p_iluc_rate, p_adds, p_adds_iter, &
    verbosity, amat)
    CLASS(AbstractLinSolver_), INTENT(INOUT) :: obj
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isInitiated
    !! is object initiated?
    CHARACTER(*), OPTIONAL, INTENT(INOUT) :: engine
    !! Name of the engine
    !! NATIVE-SERIAL ! NATIVE-OMP ! NATIVE-ACC ! NATIVE-MPI ! PETSC
    !! LIS-OMP ! LIS-MPI
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: solverName
    !! Solver name
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: ierr
    !! Error code returned by the solver
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: preconditionOption
    !! Preconditioner option. It is one of `NO_PRECONDITION`,
    !! `LEFT_PRECONDITION`, `RIGHT_PRECONDITION` and
    !! `LEFT_RIGHT_PRECONDITON`.
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: iter
    !! Current iteration number
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: maxIter
    !! Maximum iteration number
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: atol
    !! absolute tolerance
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: rtol
    !! relative tolerance
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: tol
    !! Tolerance for testing convergence
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: normRes
    !! norm Residual
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: error0
    !! initial error res or sol
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: ERROR
    !! final error in res of sol
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: convergenceIn
    !! convergence in residual or solution
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: convergenceType
    !! relative/ absolute convergence
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: relativeToRHS
    !! For relative convergence, if true, the convergence test is
    !! relative to the right hand side.
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: krylovSubspaceSize
    !! Useful for GMRES type algorithm
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: globalNumRow, globalNumColumn
    !! Size of the global problem;
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: localNumRow, localNumColumn
    !! Size of the problem on a single process
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: scale
    !! Diagonal scaling of the system, used by LIS.
    !! `scale_none`: no scaling.
    !! `scale_jacobi`: Jacobi scaling, inv(D)Ax = inv(D)b.
    !! `scale_symm_diag`: symmetric scaling,
    !! sqrt(inv(D)) A sqrt(inv(D)) x = sqrt(inv(D))b.
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: bicgstab_ell
    !! Needed for solver BiCGSTABL
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: p_ilu_lfil
    !! Sparsekit, ilu
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: p_ilu_mbloc
    !! Sparsekit, ilu
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: p_ilu_fill
    !! ILU, fill-in
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: p_hybrid_i
    !! Hybrid, the linear solver, for example, SSOR, GMRES,
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: p_hybrid_maxiter
    !! Hybrid, maximum number of iterations
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: p_hybrid_ell
    !!Hybrid, The degree l of the BiCGSTAB(l)
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: p_hybrid_restart
    !! Hybrid, The restart value of GMRES and Orthomin
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: p_is_m
    !! I+S, The parameter m of $I + \alpha {S}^{m}$
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: p_adds_iter
    !! default value is 1
    !! ILUT Additive Schwarz number of iteration
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: sor_omega
    !! The relaxation coefficient
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: p_name
    !! Name code of the preconditioner.
    !! Give it when `preconditionOption` is not `NO_PRECONDITION`.
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: p_is_alpha
    !! I+S, The parameter alpha of $I + \alpha {S}^{m}$
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: p_ilu_droptol
    !! Sparsekit, ilu
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: p_ilu_permtol
    !! Sparsekit, ilu
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: p_ilu_alpha
    !! Sparsekit, ilu, alpha
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: p_ssor_omega
    !! The relaxation coefficient omega in (0.0, 2.0)
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: p_hybrid_tol
    !! Hybrid, convergence tolerance
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: p_hybrid_omega
    !! Hybrid, The relaxation coefficient omega of the SOR
    !! omega should be in (0.0, 2.0)
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: p_sainv_drop
    !! SA-AMG, The drop criteria
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: p_saamg_theta
    !! SA-AMG, The drop criteria
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: p_saamg_unsym
    !! SA-AMG, Select the unsymmetric version
    !! The matrix structure must be symmetric
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: p_iluc_drop
    !! Crout ILU, default is 0.05, The drop criteria
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: p_iluc_rate
    !! Crout ILU, The ratio of the maximum fill-in
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: initx_zeros
    !! If true, the initial guess of the solution is zero.
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: p_adds
    !! ilut Additive Schwarz, default is true
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: verbosity
    !! Verbosity level, 0 means no output
    CLASS(AbstractMatrixField_), OPTIONAL, POINTER, INTENT(INOUT) :: amat
    !! Pointer to child of [[AbstractMatrixField_]]
  END SUBROUTINE obj_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE AbstractLinSolver_Class
