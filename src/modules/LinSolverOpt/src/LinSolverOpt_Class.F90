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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Options of the linear solvers
!
! Defines `LinSolverOpt_`, which stores the engine, solver,
! preconditioner and stopping rules of a linear solver. It also defines
! the constant `TypeLinSolverOpt` with the default options, and the
! scaling codes `scale_none`, `scale_jacobi` and `scale_symm_diag`.
!
! Changes:
!   - 2026-12-15: The scaling codes are constants of the module

MODULE LinSolverOpt_Class
USE BaseType, ONLY: TypeConvergenceOpt
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE tomlf, ONLY: toml_table
USE TxtFile_Class, ONLY: TxtFile_

IMPLICIT NONE

PRIVATE

PUBLIC :: LinSolverOpt_, TypeLinSolverOpt
PUBLIC :: scale_none, scale_jacobi, scale_symm_diag

CHARACTER(*), PARAMETER :: modName = "LinSolverOpt_Class"

INTEGER(I4B), PARAMETER :: scale_none = 0
!! no diagonal scaling
INTEGER(I4B), PARAMETER :: scale_jacobi = 1
!! Jacobi scaling
INTEGER(I4B), PARAMETER :: scale_symm_diag = 2
!! symmetric diagonal scaling

!----------------------------------------------------------------------------
!                                                              LinSolverOpt_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Linear solver options classes
!
! Holds the options of a linear solver: the engine, the solver, the
! preconditioner, the stopping rules and the preconditioner parameters.
!
! Every component has a default value. Call `Initiate` or `ImportFromToml`
! to set the options. Call `Deallocate` to reset them.
!
! The components are in these groups.
!
! - The engine as text, and the solver and preconditioner as integer
!   codes.
! - Stopping rules: `maxIter`, `rtol`, `atol`, `convergenceIn`,
!   `convergenceType` and `relativeToRHS`.
! - Solver parameters, such as `krylovSubspaceSize` and `bicgstab_ell`.
! - The scaling option `scale`. Its value is one of the module constants
!   `scale_none`, `scale_jacobi` and `scale_symm_diag`.
! - Preconditioner parameters, named after the preconditioner, such as
!   `ilu_*`, `hybrid_*`, `is_*`, `sainv_*`, `saamg_*`, `iluc_*`
!   and `adds`.
!
! @note
! The components `comm`, `myRank` and `numProcs` are not needed now.
! @endnote
!
! Changes:
!   - 2026-12-15: Real defaults have full `DFP` precision
!   - 2026-12-15: Removed the text components with the suffix `_char`
!   - 2026-12-15: Moved the scaling codes to module constants
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/Initiate_test_1.F90)
!
! See also: [[LinSolverOpt_:Initiate]], [[LinSolverOpt_:ImportFromToml1]]

TYPE :: LinSolverOpt_
  LOGICAL(LGT) :: isInit = .FALSE.
  !! `.TRUE.` after `Initiate` has run
  LOGICAL(LGT) :: relativeToRHS = .FALSE.
  !! if `.TRUE.`, relative convergence compares with the right hand side
  LOGICAL(LGT) :: initx_zeros = .TRUE.
  !! if `.TRUE.`, the initial guess of the solution is zero
  LOGICAL(LGT) :: saamg_unsym = .FALSE.
  !! if `.TRUE.`, SA-AMG uses the unsymmetric version
  LOGICAL(LGT) :: adds = .TRUE.
  !! switch of the ILUT Additive Schwarz preconditioner

  CHARACTER(128) :: engine = "NATIVE_SERIAL"
  !! name of the engine, for example `"NATIVE_SERIAL"`

  INTEGER(I4B) :: solverName = TypeSolverNameOpt%cg
  !! solver name as integer code
  INTEGER(I4B) :: globalNumRow = 0, globalNumColumn = 0
  !! number of rows and columns of the global problem
  INTEGER(I4B) :: localNumRow = 0, localNumColumn = 0
  !! number of rows and columns of the problem on one process
  INTEGER(I4B) :: comm = 0_I4B
  !! communicator, not needed now
  INTEGER(I4B) :: myRank = 0_I4B
  !! rank of the process, not needed now
  INTEGER(I4B) :: numProcs = 1_I4B
  !! number of processes, not needed now

  INTEGER(I4B) :: preconditionOption = TypePrecondOpt%NONE
  !! precondition option as integer code
  INTEGER(I4B) :: p_name = TypePrecondOpt%NONE
  !! precondition name as integer code
  INTEGER(I4B) :: convergenceIn = TypeConvergenceOpt%res
  !! convergence in residual or solution as integer code
  INTEGER(I4B) :: convergenceType = TypeConvergenceOpt%relative
  !! convergence type as integer code
  INTEGER(I4B) :: maxIter = 1000
  !! maximum number of iterations
  INTEGER(I4B) :: krylovSubspaceSize = 50
  !! size of the Krylov subspace
  INTEGER(I4B) :: bicgstab_ell = 2
  !! parameter `l` of the BiCGSTAB(l) solver
  INTEGER(I4B) :: scale = scale_none
  !! scaling option: `scale_none`, `scale_jacobi` or `scale_symm_diag`
  INTEGER(I4B) :: ilu_lfil = 5
  !! ILU parameter `lfil` of Sparsekit
  INTEGER(I4B) :: ilu_mbloc = 10
  !! ILU parameter `mbloc` of Sparsekit
  INTEGER(I4B) :: ilu_fill = 5
  !! ILU fill-in level
  INTEGER(I4B) :: hybrid_i = TypeSolverNameOpt%sor
  !! solver of the hybrid preconditioner, as an integer code
  INTEGER(I4B) :: hybrid_maxiter = 25
  !! maximum number of iterations of the hybrid preconditioner
  INTEGER(I4B) :: hybrid_ell = 2
  !! parameter `l` of BiCGSTAB(l) in the hybrid preconditioner
  INTEGER(I4B) :: hybrid_restart = 40
  !! restart value of GMRES and Orthomin in the hybrid preconditioner
  INTEGER(I4B) :: is_m = 3
  !! parameter `m` of the I+S preconditioner
  INTEGER(I4B) :: adds_iter = 1
  !! number of iterations of the Additive Schwarz preconditioner

  REAL(DFP) :: rtol = 1.0E-8_DFP
  !! relative tolerance
  REAL(DFP) :: atol = 1.0E-8_DFP
  !! absolute tolerance
  REAL(DFP) :: sor_omega = 1.9_DFP
  !! relaxation coefficient of the SOR solver
  REAL(DFP) :: ilu_droptol = 0.005_DFP
  !! ILU drop tolerance
  REAL(DFP) :: ilu_permtol = 0.1_DFP
  !! ILU pivoting tolerance
  REAL(DFP) :: ilu_alpha = 1.0_DFP
  !! ILU parameter `alpha` of Sparsekit
  REAL(DFP) :: ssor_omega = 1.0_DFP
  !! relaxation coefficient of the SSOR preconditioner
  REAL(DFP) :: hybrid_tol = 1.0E-3_DFP
  !! convergence tolerance of the hybrid preconditioner
  REAL(DFP) :: hybrid_omega = 1.5_DFP
  !! relaxation coefficient of the hybrid preconditioner
  REAL(DFP) :: is_alpha = 1.0_DFP
  !! parameter `alpha` of the I+S preconditioner
  REAL(DFP) :: sainv_drop = 0.05_DFP
  !! drop criteria of the SAINV preconditioner
  REAL(DFP) :: saamg_theta = 0.05_DFP
  !! drop criteria of the SA-AMG preconditioner
  REAL(DFP) :: iluc_drop = 0.05_DFP
  !! drop criteria of the Crout ILU preconditioner
  REAL(DFP) :: iluc_rate = 5.0_DFP
  !! ratio of the maximum fill-in of the Crout ILU preconditioner

CONTAINS
  PRIVATE

  ! CONSTRUCTOR:
  ! @ConstructorMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Initiate => obj_Initiate
  !! Initiate the linear solver options
  PROCEDURE, PUBLIC, PASS(obj) :: DEALLOCATE => obj_Deallocate
  !! Deallocate the linear solver options

  ! SET:
  ! @SetMethods
  PROCEDURE, PUBLIC, PASS(obj) :: SetParam => obj_SetParam
  !! Set parameters of linear solver options
  PROCEDURE, PUBLIC, PASS(obj) :: SetTolerance => obj_SetTolerance
  !! Set tolerance of linear solver options
  PROCEDURE, PUBLIC, PASS(obj) :: SetPrecondILU => obj_SetPrecondILU
  !! Set the ILU preconditioner parameters
  PROCEDURE, PUBLIC, PASS(obj) :: SetPrecondHybrid => obj_SetPrecondHybrid
  !! Set the Hybrid preconditioner parameters
  PROCEDURE, PUBLIC, PASS(obj) :: SetPrecondIS => obj_SetPrecondIS
  !! Set the I+S preconditioner parameters
  PROCEDURE, PUBLIC, PASS(obj) :: SetPrecondADDS => obj_SetPrecondADDS
  !! Set the Additive Schwarz preconditioner parameters
  PROCEDURE, PUBLIC, PASS(obj) :: SetPrecondSSOR => obj_SetPrecondSSOR
  !! Set the SSOR preconditioner parameter
  PROCEDURE, PUBLIC, PASS(obj) :: SetPrecondSAINV => obj_SetPrecondSAINV
  !! Set the SAINV preconditioner parameter
  PROCEDURE, PUBLIC, PASS(obj) :: SetPrecondSAAMG => obj_SetPrecondSAAMG
  !! Set the SA-AMG preconditioner parameters
  PROCEDURE, PUBLIC, PASS(obj) :: SetPrecondILUC => obj_SetPrecondILUC
  !! Set the Crout ILU preconditioner parameters

  ! GET:
  ! @GetMethods
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: SolverNameToInteger => &
    obj_SolverNameToInteger
  !! Convert solver name to integer code
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: SolverIntegerToName => &
    obj_SolverIntegerToName
  !! Convert solver integer code to string
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: PrecondOptToInteger => &
    obj_PrecondOptToInteger
  !! Convert precondition option to integer code
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: ConvergenceInToInteger => &
    obj_ConvergenceInToInteger
  !! Convert convergence in to integer code
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: &
    ConvergenceTypeToInteger => obj_ConvergenceTypeToInteger
  !! Convert convergence type to integer code
  PROCEDURE, PUBLIC, NON_OVERRIDABLE, PASS(obj) :: PrecondNameToInteger => &
    obj_PrecondNameToInteger
  !! Convert precondition name to integer code
  PROCEDURE, NON_OVERRIDABLE, PUBLIC, PASS(obj) :: ScaleToInteger => &
    obj_ScaleToInteger
  !! Convert scaling name to integer code
  PROCEDURE, PUBLIC, PASS(obj) :: IsInitiated => obj_IsInitiated
  !! Return `isInit`
  PROCEDURE, PUBLIC, PASS(obj) :: GetParam => obj_GetParam
  !! Get several options at once
  PROCEDURE, PUBLIC, PASS(obj) :: &
    GetPreconditionOption => obj_GetPreconditionOption, &
    GetPreconditionName => obj_GetPreconditionName, &
    GetSolverName => obj_GetSolverName, &
    GetBicgstabEll => obj_GetBicgstabEll, &
    GetKrylovSubspaceSize => obj_GetKrylovSubspaceSize, &
    GetSorOmega => obj_GetSorOmega, &
    GetSsorOmega => obj_GetSsorOmega, &
    GetMaxIter => obj_GetMaxIter, &
    GetScale => obj_GetScale, &
    GetRelativeTolerance => obj_GetRelativeTolerance, &
    GetInitxZeros => obj_GetInitxZeros, &
    GetRelativeToRHS => obj_GetRelativeToRHS, &
    GetIluFill => obj_GetIluFill, &
    GetHybridI => obj_GetHybridI, &
    GetHybridMaxIter => obj_GetHybridMaxIter, &
    GetHybridEll => obj_GetHybridEll, &
    GetHybridRestart => obj_GetHybridRestart, &
    GetHybridTol => obj_GetHybridTol, &
    GetHybridOmega => obj_GetHybridOmega, &
    GetIsM => obj_GetIsM, &
    GetIsAlpha => obj_GetIsAlpha, &
    GetSainvDrop => obj_GetSainvDrop, &
    GetSaamgUnsym => obj_GetSaamgUnsym, &
    GetSaamgTheta => obj_GetSaamgTheta, &
    GetIlucDrop => obj_GetIlucDrop, &
    GetIlucRate => obj_GetIlucRate, &
    GetAddsIter => obj_GetAddsIter
  !! Each `Get*` function above returns one option

  ! IO:
  ! @IOMethods
  PROCEDURE, PUBLIC, PASS(obj) :: Display => obj_Display
  !! Display the linear solver options

  !IO:
  ! @TomlMethods
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml1 => obj_ImportFromToml1
  !! Import linear solver options from a toml table
  PROCEDURE, PUBLIC, PASS(obj) :: ImportFromToml2 => obj_ImportFromToml2
  !! Import linear solver options from a toml file
  GENERIC, PUBLIC :: ImportFromToml => ImportFromToml1, &
    ImportFromToml2
  !! Import linear solver options from a toml table or a toml file

  ! IO:
  ! @HDFMethods
  PROCEDURE, PUBLIC, PASS(obj) :: IMPORT => obj_Import
  !! Read the options from an HDF5 file
  PROCEDURE, PUBLIC, PASS(obj) :: Export => obj_Export
  !! Write the options to an HDF5 file
END TYPE LinSolverOpt_

!----------------------------------------------------------------------------
!                                                           TypeLinSolverOpt
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Constant that holds the default linear solver options
!
! Every component has its default value. Use it to read a default, for
! example `TypeLinSolverOpt%maxIter`.

TYPE(LinSolverOpt_), PARAMETER :: TypeLinSolverOpt = LinSolverOpt_()

!----------------------------------------------------------------------------
!                                                            Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Initiates the linear solver options
!
! Resets `obj` to its default values, then sets every option you pass.
! Options you leave out keep their default values.
!
! This routine calls `Deallocate` first, then `SetParam` with
! `isInitiated=.TRUE.`.
!
! @note
! You should pass `solverName`. The routine does not check this.
! @endnote
!
! Changes:
!   - 2026-12-15: Options you leave out no longer keep values from an
!     earlier use of `obj`
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/Initiate_test_1.F90)
! - [test 2](|classes|LinSolverOpt/examples/Initiate_test_2.F90)
!   default values of the real options
!
! See also: [[LinSolverOpt_:SetParam]], [[LinSolverOpt_:Deallocate]]

INTERFACE
  MODULE SUBROUTINE obj_Initiate( &
    obj, engine, solverName, preconditionOption, maxIter, atol, rtol, &
    convergenceIn, convergenceType, relativeToRHS, KrylovSubspaceSize, &
    scale, initx_zeros, bicgstab_ell, sor_omega, p_name, p_ilu_lfil, &
    p_ilu_mbloc, p_ilu_droptol, p_ilu_permtol, p_ilu_alpha, p_ilu_fill, &
    p_ssor_omega, p_hybrid_i, p_hybrid_maxiter, p_hybrid_tol, &
    p_hybrid_omega, p_hybrid_ell, p_hybrid_restart, p_is_alpha, p_is_m, &
    p_sainv_drop, p_saamg_unsym, p_saamg_theta, p_iluc_drop, p_iluc_rate, &
    p_adds, p_adds_iter)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! Linear solver options
    CHARACTER(*), INTENT(IN) :: engine
    !! Engine name
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: solverName
    !! name of linear solver, it should be present
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: preconditionOption
    !! precondition option
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_name
    !! Preconditioner name.
    !! Give it when `preconditionOption` is not `NO_PRECONDITION`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: convergenceIn
    !! convergence in residual or solution
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: convergenceType
    !! relative or absolute convergence
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! LIS diagonal scaling of the system.
    !! `scale_none`: no scaling.
    !! `scale_jacobi`: Jacobi scaling, inv(D)Ax = inv(D)b.
    !! `scale_symm_diag`: symmetric scaling,
    !! sqrt(inv(D)) A sqrt(inv(D)) x = sqrt(inv(D))b.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! maximum iteration allowed
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: krylovSubspaceSize
    !! Size of the Krylov subspace, used by GMRES type solvers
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
    REAL(DFP), OPTIONAL, INTENT(IN) :: atol
    !! absolute tolerance
    REAL(DFP), OPTIONAL, INTENT(IN) :: rtol
    !! relative tolerance
    REAL(DFP), OPTIONAL, INTENT(IN) :: sor_omega
    !! The relaxation coefficient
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
    !! SAINV, the drop criteria
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_saamg_theta
    !! SA-AMG, The drop criteria
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: p_saamg_unsym
    !! SA-AMG, Select the unsymmetric version
    !! The matrix structure must be symmetric
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_iluc_drop
    !! Crout ILU, default is 0.05, The drop criteria
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_iluc_rate
    !! Crout ILU, The ratio of the maximum fill-in
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: relativeToRHS
    !! If true, the relative convergence uses the right hand side
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: initx_zeros
    !! if True, then we Set sol=0.0 as initial guess.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: p_adds
    !! ilut Additive Schwarz, default is true
  END SUBROUTINE obj_Initiate
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Resets the linear solver options to their defaults
!
! Sets every component of `obj` to its value in `TypeLinSolverOpt`.
! This includes the preconditioner parameters and the problem sizes.
! After the call, `obj` is not initiated.
!
! Changes:
!   - 2026-12-15: Resets every component, not a selection of them
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/Deallocate_test_1.F90)
! - [test 2](|classes|LinSolverOpt/examples/Deallocate_test_2.F90)
!
! See also: [[LinSolverOpt_:Initiate]]

INTERFACE
  MODULE SUBROUTINE obj_Deallocate(obj)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! Linear solver options
  END SUBROUTINE obj_Deallocate
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetTolerance@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Sets the tolerances of the linear solver
!
! Sets the absolute tolerance `atol` and the relative tolerance `rtol`.
! A tolerance you leave out keeps its current value.
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/SetTolerance_test_1.F90)
!
! See also: [[LinSolverOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetTolerance(obj, atol, rtol)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! Linear solver options
    REAL(DFP), OPTIONAL, INTENT(IN) :: atol
    !! absolute tolerance
    REAL(DFP), OPTIONAL, INTENT(IN) :: rtol
    !! relative tolerance
  END SUBROUTINE obj_SetTolerance
END INTERFACE

!----------------------------------------------------------------------------
!                                                         SetParam@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Sets any of the linear solver options
!
! Sets each option that you pass. Options you leave out keep their
! current values. Use this routine to change a few options of an
! initiated object.
!
! The preconditioner parameters start with `p_`. Each group has its own
! setter, for example [[LinSolverOpt_:SetPrecondILU]].
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/SetParam_test_1.F90)
!
! See also: [[LinSolverOpt_:Initiate]], [[LinSolverOpt_:SetTolerance]]

INTERFACE
  MODULE SUBROUTINE obj_SetParam( &
    obj, isInitiated, engine, solverName, preconditionOption, &
    maxIter, atol, rtol, convergenceIn, convergenceType, relativeToRHS, &
    krylovSubspaceSize, globalNumRow, globalNumColumn, localNumRow, &
    localNumColumn, scale, initx_zeros, bicgstab_ell, sor_omega, p_name, &
    p_ilu_lfil, p_ilu_mbloc, p_ilu_droptol, p_ilu_permtol, p_ilu_alpha, &
    p_ilu_fill, p_ssor_omega, p_hybrid_i, p_hybrid_maxiter, p_hybrid_tol, &
    p_hybrid_omega, p_hybrid_ell, p_hybrid_restart, p_is_alpha, p_is_m, &
    p_sainv_drop, p_saamg_unsym, p_saamg_theta, p_iluc_drop, p_iluc_rate, &
    p_adds, p_adds_iter)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! Linear solver options
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isInitiated
    !! is object initiated?
    CHARACTER(*), OPTIONAL, INTENT(IN) :: engine
    !! Name of the engine
    !! NATIVE-SERIAL ! NATIVE-OMP ! NATIVE-ACC ! NATIVE-MPI ! PETSC
    !! LIS-OMP ! LIS-MPI
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: solverName
    !! Solver name
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: preconditionOption
    !! Preconditioner option. It is one of `NO_PRECONDITION`,
    !! `LEFT_PRECONDITION`, `RIGHT_PRECONDITION` and
    !! `LEFT_RIGHT_PRECONDITON`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: maxIter
    !! Maximum iteration number
    REAL(DFP), OPTIONAL, INTENT(IN) :: atol
    !! absolute tolerance
    REAL(DFP), OPTIONAL, INTENT(IN) :: rtol
    !! relative tolerance
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: convergenceIn
    !! convergence in residual or solution
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: convergenceType
    !! relative/ absolute convergence
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: relativeToRHS
    !! For relative convergence, compare against the right hand side
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: krylovSubspaceSize
    !! Useful for GMRES type algorithm
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: globalNumRow, globalNumColumn
    !! Size of the global problem;
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: localNumRow, localNumColumn
    !! Size of the problem on a single process
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: scale
    !! LIS diagonal scaling of the system.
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
    !! Preconditioner name.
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
    !! SAINV, the drop criteria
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
    !! if True, then we Set sol=0.0 as initial guess.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: p_adds
    !! ilut Additive Schwarz, default is true
  END SUBROUTINE obj_SetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                                    SetPrecondILU@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Sets the parameters of the ILU preconditioner
!
! Sets the ILU parameters you pass. Parameters you leave out keep their
! current values.
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/SetPrecondILU_test_1.F90)
!
! See also: [[LinSolverOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetPrecondILU( &
    obj, p_ilu_lfil, p_ilu_mbloc, p_ilu_droptol, p_ilu_permtol, p_ilu_alpha, &
    p_ilu_fill)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! Linear solver options
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_ilu_lfil
    !! Sparsekit, ilu
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_ilu_mbloc
    !! Sparsekit, ilu
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_ilu_droptol
    !! Sparsekit, ilu
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_ilu_permtol
    !! Sparsekit, ilu
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_ilu_alpha
    !! Sparsekit, ilu, alpha
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_ilu_fill
    !! ILU, fill-in
  END SUBROUTINE obj_SetPrecondILU
END INTERFACE

!----------------------------------------------------------------------------
!                                                 SetPrecondHybrid@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Sets the parameters of the Hybrid preconditioner
!
! Sets the Hybrid parameters you pass. Parameters you leave out keep
! their current values.
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/SetPrecondHybrid_test_1.F90)
!
! See also: [[LinSolverOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetPrecondHybrid( &
    obj, p_hybrid_i, p_hybrid_maxiter, p_hybrid_tol, p_hybrid_omega, &
    p_hybrid_ell, p_hybrid_restart)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! Linear solver options
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_hybrid_i
    !! Hybrid, the linear solver, for example, SSOR, GMRES,
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_hybrid_maxiter
    !! Hybrid, maximum number of iterations
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_hybrid_tol
    !! Hybrid, convergence tolerance
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_hybrid_omega
    !! Hybrid, The relaxation coefficient omega of the SOR
    !! omega should be in (0.0, 2.0)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_hybrid_ell
    !!Hybrid, The degree l of the BiCGSTAB(l)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_hybrid_restart
    !! Hybrid, The restart value of GMRES and Orthomin
  END SUBROUTINE obj_SetPrecondHybrid
END INTERFACE

!----------------------------------------------------------------------------
!                                                     SetPrecondIS@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Sets the parameters of the I+S preconditioner
!
! Sets the parameters `p_is_m` and `p_is_alpha` of the preconditioner
! $I + \alpha S^m$. A parameter you leave out keeps its current value.
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/SetPrecondIS_test_1.F90)
!
! See also: [[LinSolverOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetPrecondIS(obj, p_is_m, p_is_alpha)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! Linear solver options
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_is_alpha
    !! I+S, The parameter alpha of $I + \alpha {S}^{m}$
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_is_m
    !! I+S, The parameter m of $I + \alpha {S}^{m}$
  END SUBROUTINE obj_SetPrecondIS
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetPrecondADDS@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Sets the parameters of the Additive Schwarz preconditioner
!
! Sets `p_adds` and `p_adds_iter` for the ILUT Additive Schwarz
! preconditioner. A parameter you leave out keeps its current value.
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/SetPrecondADDS_test_1.F90)
!
! See also: [[LinSolverOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetPrecondADDS(obj, p_adds_iter, p_adds)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! Linear solver options
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: p_adds_iter
    !! default value is 1
    !! ILUT Additive Schwarz number of iteration
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: p_adds
    !! ilut Additive Schwarz, default is true
  END SUBROUTINE obj_SetPrecondADDS
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetPrecondSSOR@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Sets the parameter of the SSOR preconditioner
!
! Sets the relaxation coefficient `p_ssor_omega`. If you leave it out,
! the current value stays.
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/SetPrecondSSOR_test_1.F90)
!
! See also: [[LinSolverOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetPrecondSSOR(obj, p_ssor_omega)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! Linear solver options
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_ssor_omega
    !! The relaxation coefficient omega in (0.0, 2.0)
  END SUBROUTINE obj_SetPrecondSSOR
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetPrecondSAINV@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Sets the parameter of the SAINV preconditioner
!
! Sets the drop criteria `p_sainv_drop`. If you leave it out, the
! current value stays.
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/SetPrecondSAINV_test_1.F90)
!
! See also: [[LinSolverOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetPrecondSAINV(obj, p_sainv_drop)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! Linear solver options
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_sainv_drop
    !! SAINV, the drop criteria
  END SUBROUTINE obj_SetPrecondSAINV
END INTERFACE

!----------------------------------------------------------------------------
!                                                  SetPrecondSAAMG@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Sets the parameters of the SAAMG preconditioner
!
! Sets `p_saamg_theta` and `p_saamg_unsym` for the smoothed aggregation
! algebraic multigrid (SA-AMG) preconditioner. A parameter you leave out
! keeps its current value.
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/SetPrecondSAAMG_test_1.F90)
!
! See also: [[LinSolverOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetPrecondSAAMG(obj, p_saamg_theta, p_saamg_unsym)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! Linear solver options
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_saamg_theta
    !! SA-AMG, the drop criteria
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: p_saamg_unsym
    !! SA-AMG, selects the unsymmetric version.
    !! The matrix structure must still be symmetric.
  END SUBROUTINE obj_SetPrecondSAAMG
END INTERFACE

!----------------------------------------------------------------------------
!                                                   SetPrecondILUC@SetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Sets the parameters of the ILUC preconditioner
!
! Sets `p_iluc_drop` and `p_iluc_rate` for the Crout ILU preconditioner.
! A parameter you leave out keeps its current value.
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/SetPrecondILUC_test_1.F90)
!
! See also: [[LinSolverOpt_:SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_SetPrecondILUC(obj, p_iluc_drop, p_iluc_rate)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! Linear solver options
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_iluc_drop
    !! Crout ILU, the drop criteria
    REAL(DFP), OPTIONAL, INTENT(IN) :: p_iluc_rate
    !! Crout ILU, the ratio of the maximum fill-in
  END SUBROUTINE obj_SetPrecondILUC
END INTERFACE

!----------------------------------------------------------------------------
!                                                           Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Displays the linear solver options
!
! Prints `msg`, then every option of `obj`, one per line.
! Without `msg`, it prints the options alone.
! Each line starts with the name of the component, such as `maxIter`
! or `ilu_fill`. Solvers, preconditioners and similar choices appear as
! integer codes.
!
! If `obj` is not initiated, it prints `isInitiated` and stops.
!
! Changes:
!   - 2026-12-15: You can leave out `msg`
!   - 2026-12-15: Prints every option, with the preconditioner parameters
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/Display_test_1.F90)
! - [test 2](|classes|LinSolverOpt/examples/Display_test_2.F90)
!   call without `msg`
! - [test 3](|classes|LinSolverOpt/examples/Display_test_3.F90)
!   all printed options

INTERFACE
  MODULE SUBROUTINE obj_Display(obj, msg, unitno)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! Linear solver options
    CHARACTER(*), INTENT(IN), OPTIONAL :: msg
    !! message printed before the options
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number to print to
  END SUBROUTINE obj_Display
END INTERFACE

!----------------------------------------------------------------------------
!                                              SolverNameToInteger@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-09
! summary: Converts a linear solver name to its integer code
!
! Returns the integer code of the solver called `name`.
! The comparison ignores case. Some solvers have short aliases,
! for example `"BCG"` for `"BICG"` and `"GMR"` for `"GMRES"`.
!
! @warning
! If the name is unknown, the result is not set. In debug builds, the
! routine raises an error instead.
! @endwarning
!
! Returns:
!   ans : INTEGER(I4B) - solver code, as in `TypeSolverNameOpt`
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/SolverNameToInteger_test_1.F90)
!
! See also: [[LinSolverOpt_:SolverIntegerToName]]

INTERFACE
  MODULE FUNCTION obj_SolverNameToInteger(obj, name) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! Linear solver options
    CHARACTER(*), INTENT(IN) :: name
    !! name of the solver, for example `"CG"` or `"GMRES"`
    INTEGER(I4B) :: ans
    !! integer code of the solver
  END FUNCTION obj_SolverNameToInteger
END INTERFACE

!----------------------------------------------------------------------------
!                                              SolverIntegerToName@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-03-15
! summary: Converts a linear solver integer code to its name
!
! Returns the upper-case name of the solver with the code `name`.
! For the Orthomin solver, the name is `"ORTHOMIN"`.
!
! @warning
! If the code is unknown, the result is not set. In debug builds, the
! routine raises an error instead.
! @endwarning
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - name of the solver
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/SolverIntegerToName_test_1.F90)
!
! See also: [[LinSolverOpt_:SolverNameToInteger]]

INTERFACE
  MODULE FUNCTION obj_SolverIntegerToName(obj, name) RESULT(Ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! Linear solver options
    INTEGER(I4B), INTENT(IN) :: name
    !! integer code of the solver, as in `TypeSolverNameOpt`
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the solver
  END FUNCTION obj_SolverIntegerToName
END INTERFACE

!----------------------------------------------------------------------------
!                                              PrecondOptToInteger@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-09
! summary: Converts a preconditioner side name to its integer code
!
! Returns the code of the preconditioner side called `name`.
! The comparison ignores case.
!
! - `"LEFT"` or `"LEFT_PRECONDITION"` gives the left code.
! - `"RIGHT"` or `"RIGHT_PRECONDITION"` gives the right code.
! - `"LEFTRIGHT"`, `"RIGHTLEFT"`, `"LEFTRIGHT_PRECONDITION"` or
!   `"RIGHTLEFT_PRECONDITION"` gives the two-sided code.
! - Any other name gives the no-preconditioner code.
!
! Returns:
!   ans : INTEGER(I4B) - code, as in `TypePrecondOpt`
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/PrecondOptToInteger_test_1.F90)
!
! See also: [[LinSolverOpt_:PrecondNameToInteger]]

INTERFACE
  MODULE FUNCTION obj_PrecondOptToInteger(obj, name) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! Linear solver options
    CHARACTER(*), INTENT(IN) :: name
    !! name of the preconditioner side, for example `"LEFT"`
    INTEGER(I4B) :: ans
    !! integer code of the preconditioner side
  END FUNCTION obj_PrecondOptToInteger
END INTERFACE

!----------------------------------------------------------------------------
!                                           ConvergenceInToInteger@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-09
! summary: Converts a convergence quantity name to its integer code
!
! Returns the code that tells which quantity the solver checks for
! convergence. The comparison ignores case.
!
! - `"RESIDUAL"` gives the residual code.
! - `"SOL"` gives the solution code.
! - `"RESIDUALSOL"` or `"SOLRESIDUAL"` gives the code for both.
! - Any other name gives the residual code.
!
! Returns:
!   ans : INTEGER(I4B) - code, as in `TypeConvergenceOpt`
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/ConvergenceInToInteger_test_1.F90)
!
! See also: [[LinSolverOpt_:ConvergenceTypeToInteger]]

INTERFACE
  MODULE FUNCTION obj_ConvergenceInToInteger(obj, name) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! Linear solver options
    CHARACTER(*), INTENT(IN) :: name
    !! name of the convergence quantity, for example `"RESIDUAL"`
    INTEGER(I4B) :: ans
    !! integer code of the convergence quantity
  END FUNCTION obj_ConvergenceInToInteger
END INTERFACE

!----------------------------------------------------------------------------
!                                         ConvergenceTypeToInteger@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-09
! summary: Converts a convergence type name to its integer code
!
! Returns the code of the convergence type called `name`.
! The comparison ignores case.
!
! - `"RELATIVE"` gives the relative code.
! - `"ABSOLUTE"` gives the absolute code.
! - Any other name gives the relative code.
!
! Returns:
!   ans : INTEGER(I4B) - code, as in `TypeConvergenceOpt`
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/ConvergenceTypeToInteger_test_1.F90)
!
! See also: [[LinSolverOpt_:ConvergenceInToInteger]]

INTERFACE
  MODULE FUNCTION obj_ConvergenceTypeToInteger(obj, name) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! Linear solver options
    CHARACTER(*), INTENT(IN) :: name
    !! name of the convergence type, `"RELATIVE"` or `"ABSOLUTE"`
    INTEGER(I4B) :: ans
    !! integer code of the convergence type
  END FUNCTION obj_ConvergenceTypeToInteger
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ScaleToInteger@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-09
! summary: Converts a scaling name to its integer code
!
! Returns the code of the diagonal scaling called `name`.
! The comparison ignores case.
!
! - `"JACOBI"` gives `scale_jacobi`.
! - `"SYMDIAG"` gives `scale_symm_diag`.
! - Any other name gives `scale_none`.
!
! These codes are constants of this module.
!
! Returns:
!   ans : INTEGER(I4B) - scaling code
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/ScaleToInteger_test_1.F90)
!
! See also: [[LinSolverOpt_:SetParam]]

INTERFACE
  MODULE FUNCTION obj_ScaleToInteger(obj, name) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! Linear solver options
    CHARACTER(*), INTENT(IN) :: name
    !! name of the scaling, `"JACOBI"` or `"SYMDIAG"`
    INTEGER(I4B) :: ans
    !! integer code of the scaling
  END FUNCTION obj_ScaleToInteger
END INTERFACE

!----------------------------------------------------------------------------
!                                             PrecondNameToInteger@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-09
! summary: Converts a preconditioner name to its integer code
!
! Returns the code of the preconditioner called `name`.
! The comparison ignores case.
!
! The known names are `"NONE"`, `"JACOBI"`, `"ILU"`, `"SSOR"`,
! `"HYBRID"`, `"IS"`, `"SAINV"`, `"SAAMG"`, `"ILUC"`, `"ADDS"`,
! `"ILUTP"`, `"ILUD"`, `"ILUDP"`, `"ILU0"`, `"ILUK"` and `"ILUT"`.
! Any other name gives the no-preconditioner code.
!
! Returns:
!   ans : INTEGER(I4B) - code, as in `TypePrecondOpt`
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/PrecondNameToInteger_test_1.F90)
!
! See also: [[LinSolverOpt_:PrecondOptToInteger]]

INTERFACE
  MODULE FUNCTION obj_PrecondNameToInteger(obj, name) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! Linear solver options
    CHARACTER(*), INTENT(IN) :: name
    !! name of the preconditioner, for example `"ILU"`
    INTEGER(I4B) :: ans
    !! integer code of the preconditioner
  END FUNCTION obj_PrecondNameToInteger
END INTERFACE

!----------------------------------------------------------------------------
!                                                      IsInitiated@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Checks whether the linear solver options are ready
!
! Returns `.TRUE.` if you have called `Initiate` on `obj`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` after `Initiate`
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/IsInitiated_test_1.F90)

INTERFACE
  MODULE FUNCTION obj_IsInitiated(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(in) :: obj
    !! linear solver options
    LOGICAL(LGT) :: ans
    !! `.TRUE.` after `Initiate`
  END FUNCTION obj_IsInitiated
END INTERFACE

!----------------------------------------------------------------------------
!                                                         GetParam@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-18
! summary: Gets the parameters of the linear solver options
!
! Copies the stored options of `obj` into the optional arguments.
! It fills the arguments you pass and skips the others.
! Each argument is `INTENT(INOUT)`, so pass a variable of the right type.
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetParam_test_1.F90)
!
! See also: [[obj_SetParam]]

INTERFACE
  MODULE SUBROUTINE obj_GetParam( &
    obj, isInitiated, engine, solverName, preconditionOption, &
    maxIter, atol, rtol, convergenceIn, convergenceType, relativeToRHS, &
    krylovSubspaceSize, globalNumRow, globalNumColumn, localNumRow, &
    localNumColumn, scale, initx_zeros, bicgstab_ell, sor_omega, p_name, &
    p_ilu_lfil, p_ilu_mbloc, p_ilu_droptol, p_ilu_permtol, p_ilu_alpha, &
    p_ilu_fill, p_ssor_omega, p_hybrid_i, p_hybrid_maxiter, p_hybrid_tol, &
    p_hybrid_omega, p_hybrid_ell, p_hybrid_restart, p_is_alpha, p_is_m, &
    p_sainv_drop, p_saamg_unsym, p_saamg_theta, p_iluc_drop, p_iluc_rate, &
    p_adds, p_adds_iter)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: isInitiated
    !! is object initiated?
    CHARACTER(*), OPTIONAL, INTENT(INOUT) :: engine
    !! Name of the engine
    !! NATIVE-SERIAL ! NATIVE-OMP ! NATIVE-ACC ! NATIVE-MPI ! PETSC
    !! LIS-OMP ! LIS-MPI
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: solverName
    !! Solver name
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: preconditionOption
    !! Preconditioner option. It is one of `NO_PRECONDITION`,
    !! `LEFT_PRECONDITION`, `RIGHT_PRECONDITION` and
    !! `LEFT_RIGHT_PRECONDITON`.
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: maxIter
    !! Maximum iteration number
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: atol
    !! absolute tolerance
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: rtol
    !! relative tolerance
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: convergenceIn
    !! convergence in residual or solution
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: convergenceType
    !! relative/ absolute convergence
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: relativeToRHS
    !! For relative convergence, compare against the right hand side
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: krylovSubspaceSize
    !! Useful for GMRES type algorithm
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: globalNumRow, globalNumColumn
    !! Size of the global problem;
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: localNumRow, localNumColumn
    !! Size of the problem on a single process
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: scale
    !! LIS diagonal scaling of the system.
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
    !! Preconditioner name.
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
    !! SAINV, the drop criterion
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
    !! if True, then we Set sol=0.0 as initial guess.
    LOGICAL(LGT), OPTIONAL, INTENT(INOUT) :: p_adds
    !! ilut Additive Schwarz, default is true
  END SUBROUTINE obj_GetParam
END INTERFACE

!----------------------------------------------------------------------------
!                                            GetPreconditionOption@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-03
! summary: Returns the precondition option
!
! Returns the precondition option stored in `obj`.
! It is one of `NO_PRECONDITION`, `LEFT_PRECONDITION`,
! `RIGHT_PRECONDITION` and `LEFT_RIGHT_PRECONDITON`.
!
! Returns:
!   ans : INTEGER(I4B) - precondition option
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetSolverName_test_1.F90)
!
! See also: [[obj_GetPreconditionName]], [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetPreconditionOption(obj) RESULT(Ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! precondition option
  END FUNCTION obj_GetPreconditionOption
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetPreconditionName@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-03
! summary: Returns the integer code of the preconditioner
!
! Returns the preconditioner code `p_name` stored in `obj`.
! It has meaning when the precondition option is not `NO_PRECONDITION`.
!
! Returns:
!   ans : INTEGER(I4B) - integer code of the preconditioner
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetSolverName_test_1.F90)
!
! See also: [[obj_GetPreconditionOption]], [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetPreconditionName(obj) RESULT(Ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! integer code of the preconditioner
  END FUNCTION obj_GetPreconditionName
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetSolverName@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the integer code of the linear solver
!
! Returns the solver code stored in `obj`. Use `SolverIntegerToName` to
! convert the code to a name.
!
! Returns:
!   ans : INTEGER(I4B) - integer code of the solver
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetSolverName_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetSolverName(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! integer code of the solver
  END FUNCTION obj_GetSolverName
END INTERFACE

!----------------------------------------------------------------------------
!                                                  GetBicgstabEll@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the parameter l of the BiCGSTAB(l) solver
!
! Returns the value of `bicgstab_ell` stored in `obj`.
! The BiCGSTABL solver needs it.
!
! Returns:
!   ans : INTEGER(I4B) - degree l of BiCGSTAB(l)
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetSolverName_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetBicgstabEll(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! degree l of BiCGSTAB(l)
  END FUNCTION obj_GetBicgstabEll
END INTERFACE

!----------------------------------------------------------------------------
!                                           GetKrylovSubspaceSize@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the size of the Krylov subspace
!
! Returns the value of `krylovSubspaceSize` stored in `obj`.
! GMRES type solvers use it.
!
! Returns:
!   ans : INTEGER(I4B) - size of the Krylov subspace
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetSolverName_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetKrylovSubspaceSize(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! size of the Krylov subspace
  END FUNCTION obj_GetKrylovSubspaceSize
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetSorOmega@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the relaxation coefficient of the SOR solver
!
! Returns the value of `sor_omega` stored in `obj`.
! This is the coefficient of the SOR solver.
! For the SSOR preconditioner, see [[obj_GetSsorOmega]].
!
! Returns:
!   ans : REAL(DFP) - relaxation coefficient of the SOR solver
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetSolverName_test_1.F90)
!
! See also: [[obj_GetSsorOmega]], [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetSorOmega(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    REAL(DFP) :: ans
    !! relaxation coefficient of the SOR solver
  END FUNCTION obj_GetSorOmega
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetSsorOmega@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the relaxation coefficient of the SSOR preconditioner
!
! Returns the value of `ssor_omega` stored in `obj`.
! For the SOR solver, see [[obj_GetSorOmega]].
!
! Returns:
!   ans : REAL(DFP) - relaxation coefficient of the SSOR preconditioner
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetIluFill_test_1.F90)
!
! See also: [[obj_GetSorOmega]], [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetSsorOmega(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    REAL(DFP) :: ans
    !! relaxation coefficient of the SSOR preconditioner
  END FUNCTION obj_GetSsorOmega
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetMaxIter@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the maximum number of iterations
!
! Returns the value of `maxIter` stored in `obj`.
!
! Returns:
!   ans : INTEGER(I4B) - maximum number of iterations
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetSolverName_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetMaxIter(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! maximum number of iterations
  END FUNCTION obj_GetMaxIter
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetScale@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the scaling option of the linear system
!
! Returns the scaling option `scale` stored in `obj`.
! It tells LIS how to scale the linear system.
! The default is `scale_none`, which means no scaling.
!
! Returns:
!   ans : INTEGER(I4B) - scaling option
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetSolverName_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetScale(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! scaling option
  END FUNCTION obj_GetScale
END INTERFACE

!----------------------------------------------------------------------------
!                                             GetRelativeTolerance@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the relative tolerance
!
! Returns the value of `rtol` stored in `obj`.
! The default is `1.0E-8`.
!
! Returns:
!   ans : REAL(DFP) - relative tolerance
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetSolverName_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetRelativeTolerance(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    REAL(DFP) :: ans
    !! relative tolerance
  END FUNCTION obj_GetRelativeTolerance
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetInitxZeros@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Tells whether the solver starts from a zero initial guess
!
! Returns the value of `initx_zeros` stored in `obj`.
! If it is `.TRUE.`, the solver starts from a zero initial guess.
! The default is `.TRUE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a zero initial guess
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetSolverName_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetInitxZeros(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    LOGICAL(LGT) :: ans
    !! `.TRUE.` for a zero initial guess
  END FUNCTION obj_GetInitxZeros
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetRelativeToRHS@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Tells whether convergence is relative to the right hand side
!
! Returns the value of `relativeToRHS` stored in `obj`.
! If it is `.TRUE.`, the relative convergence test compares against
! the right hand side vector.
! The default is `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if the test uses the right hand side
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetSolverName_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetRelativeToRHS(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the test uses the right hand side
  END FUNCTION obj_GetRelativeToRHS
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetIluFill@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the fill-in level of the ILU preconditioner
!
! Returns the value of `ilu_fill` stored in `obj`.
! The default is 5.
!
! Returns:
!   ans : INTEGER(I4B) - fill-in level of the ILU preconditioner
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetIluFill_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetIluFill(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! fill-in level of the ILU preconditioner
  END FUNCTION obj_GetIluFill
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetHybridI@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the integer code of the hybrid preconditioner solver
!
! Returns the value of `hybrid_i` stored in `obj`.
! It is the integer code of the solver that the hybrid preconditioner
! uses inside. The default is the code of SOR.
!
! Returns:
!   ans : INTEGER(I4B) - integer code of the inner solver
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetHybridI_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetHybridI(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! integer code of the inner solver
  END FUNCTION obj_GetHybridI
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetHybridMaxIter@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the maximum iterations of the hybrid preconditioner
!
! Returns the value of `hybrid_maxiter` stored in `obj`.
! The default is 25.
!
! Returns:
!   ans : INTEGER(I4B) - maximum number of iterations
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetHybridI_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetHybridMaxIter(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! maximum number of iterations
  END FUNCTION obj_GetHybridMaxIter
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetHybridEll@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the BiCGSTAB(l) degree of the hybrid preconditioner
!
! Returns the value of `hybrid_ell` stored in `obj`.
! It is the degree l of BiCGSTAB(l) inside the hybrid preconditioner.
! The default is 2.
!
! Returns:
!   ans : INTEGER(I4B) - degree l of BiCGSTAB(l)
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetHybridI_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetHybridEll(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! degree l of BiCGSTAB(l)
  END FUNCTION obj_GetHybridEll
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetHybridRestart@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the restart value of the hybrid preconditioner
!
! Returns the value of `hybrid_restart` stored in `obj`.
! It is the restart value of GMRES and Orthomin inside the hybrid
! preconditioner. The default is 40.
!
! Returns:
!   ans : INTEGER(I4B) - restart value
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetHybridI_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetHybridRestart(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! restart value
  END FUNCTION obj_GetHybridRestart
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetHybridTol@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the tolerance of the hybrid preconditioner
!
! Returns the value of `hybrid_tol` stored in `obj`.
! It is the convergence tolerance of the hybrid preconditioner.
! The default is `1.0E-3`.
!
! Returns:
!   ans : REAL(DFP) - convergence tolerance
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetHybridI_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetHybridTol(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    REAL(DFP) :: ans
    !! convergence tolerance
  END FUNCTION obj_GetHybridTol
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetHybridOmega@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the relaxation coefficient of the hybrid preconditioner
!
! Returns the value of `hybrid_omega` stored in `obj`.
! It is the relaxation coefficient omega of the SOR part of the hybrid
! preconditioner. It should lie in `(0.0, 2.0)`. The default is `1.5`.
!
! Returns:
!   ans : REAL(DFP) - relaxation coefficient
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetHybridI_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetHybridOmega(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    REAL(DFP) :: ans
    !! relaxation coefficient
  END FUNCTION obj_GetHybridOmega
END INTERFACE

!----------------------------------------------------------------------------
!                                                           GetIsM@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the parameter m of the I+S preconditioner
!
! Returns the value of `is_m` stored in `obj`.
! It is the power `m` in the preconditioner $I + \alpha S^m$.
! The default is 3.
!
! Returns:
!   ans : INTEGER(I4B) - power m
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetIluFill_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetIsM(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! power m
  END FUNCTION obj_GetIsM
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetIsAlpha@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the parameter alpha of the I+S preconditioner
!
! Returns the value of `is_alpha` stored in `obj`.
! It is the factor `alpha` in the preconditioner $I + \alpha S^m$.
! The default is `1.0`.
!
! Returns:
!   ans : REAL(DFP) - factor alpha
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetIluFill_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetIsAlpha(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    REAL(DFP) :: ans
    !! factor alpha
  END FUNCTION obj_GetIsAlpha
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetSainvDrop@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the drop tolerance of the SAINV preconditioner
!
! Returns the value of `sainv_drop` stored in `obj`.
! It is the drop tolerance of the SAINV preconditioner.
! The default is `0.05`.
!
! Returns:
!   ans : REAL(DFP) - drop tolerance
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetIluFill_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetSainvDrop(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    REAL(DFP) :: ans
    !! drop tolerance
  END FUNCTION obj_GetSainvDrop
END INTERFACE

!----------------------------------------------------------------------------
!                                                   GetSaamgUnsym@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the unsymmetric flag of the SA-AMG preconditioner
!
! Returns the value of `saamg_unsym` stored in `obj`.
! If it is true, the SA-AMG preconditioner uses the unsymmetric version.
! The default is `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - true for the unsymmetric version
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetIluFill_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetSaamgUnsym(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    LOGICAL(LGT) :: ans
    !! true for the unsymmetric version
  END FUNCTION obj_GetSaamgUnsym
END INTERFACE

!----------------------------------------------------------------------------
!                                                 GetSaamgTheta@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the theta parameter of the SA-AMG preconditioner
!
! Returns the value of `saamg_theta` stored in `obj`.
! It is the drop criterion `theta` of the SA-AMG preconditioner.
! The default is `0.05`.
!
! Returns:
!   ans : REAL(DFP) - drop criterion theta
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetIluFill_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetSaamgTheta(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    REAL(DFP) :: ans
    !! drop criterion theta
  END FUNCTION obj_GetSaamgTheta
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetIlucDrop@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the drop tolerance of the Crout ILU preconditioner
!
! Returns the value of `iluc_drop` stored in `obj`.
! It is the drop tolerance of the Crout ILU preconditioner.
! The default is `0.05`.
!
! Returns:
!   ans : REAL(DFP) - drop tolerance
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetIluFill_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetIlucDrop(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    REAL(DFP) :: ans
    !! drop tolerance
  END FUNCTION obj_GetIlucDrop
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetIlucRate@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the fill-in ratio of the Crout ILU preconditioner
!
! Returns the value of `iluc_rate` stored in `obj`.
! It is the ratio of the maximum fill-in of the Crout ILU
! preconditioner. The default is `5.0`.
!
! Returns:
!   ans : REAL(DFP) - maximum fill-in ratio
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetIluFill_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetIlucRate(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    REAL(DFP) :: ans
    !! maximum fill-in ratio
  END FUNCTION obj_GetIlucRate
END INTERFACE

!----------------------------------------------------------------------------
!                                                      GetAddsIter@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Returns the iteration count of the ADDS preconditioner
!
! Returns the value of `adds_iter` stored in `obj`.
! It is the iteration count of the additive Schwarz preconditioner.
! The default is 1.
!
! Returns:
!   ans : INTEGER(I4B) - iteration count
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/GetIluFill_test_1.F90)
!
! See also: [[obj_GetParam]]

INTERFACE
  MODULE FUNCTION obj_GetAddsIter(obj) RESULT(ans)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    INTEGER(I4B) :: ans
    !! iteration count
  END FUNCTION obj_GetAddsIter
END INTERFACE

!----------------------------------------------------------------------------
!                                                  ImportFromToml@TomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Initiate object from toml table
!
! Reads the solver options from `table` into `obj`.
! The routine first deallocates `obj` and marks it as initiated.
! A key that is missing in `table` keeps its default value.
!
! The routine reads these keys of `table`.
!
! - `engine`, `solverName`, `convergenceIn`, `convergenceType`, `scale`
! - `maxIter`, `krylovSubspaceSize`, `rtol`, `atol`
! - `relativeToRHS`, `initx_zeros`, `bicgstab_ell`, `sor_omega`
!
! Next it looks for a subtable `precondition`.
! If the subtable is missing, the routine stops here.
! Otherwise it reads the keys `option` and `name` from the subtable.
! Then it reads the preconditioner parameters from the subtable named
! after the preconditioner, such as `ILU` or `HYBRID`. `ILU`, `ILUT`,
! `ILUTP`, `ILUD`, `ILUDP`, `ILU0` and `ILUK` have the same keys: `lfil`,
! `mbloc`, `fill`, `droptol`, `permtol` and `alpha`.
!
! Changes:
!   - 2026-12-21: Reads the parameters of `ILUT`, `ILUTP`, `ILUD`,
!     `ILUDP`, `ILU0` and `ILUK`, easifem/classes#671
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/ImportFromToml_test_1.F90)
!   table without a `precondition` subtable
! - [test 2](|classes|LinSolverOpt/examples/ImportFromToml_test_2.F90)
!   ILU, ILUTP and Hybrid preconditioners, read through
!   `ImportFromToml2`
! - [test 3](|classes|LinSolverOpt/examples/ImportFromToml_test_3.F90)
!   the other preconditioners, read through `ImportFromToml2`
!
! See also: [[LinSolverOpt_:ImportFromToml2]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml1(obj, table)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! linear solver options
    TYPE(toml_table), INTENT(INOUT) :: table
    !! toml table that holds the options
  END SUBROUTINE obj_ImportFromToml1
END INTERFACE

!----------------------------------------------------------------------------
!                                           ImportFromToml@ImportTomlMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-11-08
! summary: Initiate object from toml file
!
! Reads the solver options from a table of a TOML file into `obj`.
! The table is the one called `tomlName`.
!
! 1. Read the file given by `afile` or `filename`.
! 2. Find the table `tomlName` in it.
! 3. Read the options from that table.
!
! Step 3 follows the rules of [[LinSolverOpt_:ImportFromToml1]].
! A key that is missing in the table keeps its default value.
!
! @note
! Give either `afile` or `filename`.
! @endnote
!
! Changes:
!   - 2026-12-15: Removed the unused argument `printToml`
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/ImportFromToml_test_1.F90)
!   table without a `precondition` subtable
! - [test 2](|classes|LinSolverOpt/examples/ImportFromToml_test_2.F90)
!   file with the ILU and Hybrid preconditioners
! - [test 3](|classes|LinSolverOpt/examples/ImportFromToml_test_3.F90)
!   file with the other preconditioners
!
! See also: [[LinSolverOpt_:ImportFromToml1]]

INTERFACE
  MODULE SUBROUTINE obj_ImportFromToml2(obj, tomlName, afile, filename)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! linear solver options
    CHARACTER(*), INTENT(IN) :: tomlName
    !! name of the table that holds the options
    TYPE(TxtFile_), OPTIONAL, INTENT(INOUT) :: afile
    !! text file that holds the TOML data
    CHARACTER(*), OPTIONAL, INTENT(IN) :: filename
    !! name of the TOML file, used when `afile` is not given
  END SUBROUTINE obj_ImportFromToml2
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Export@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Write the options to an HDF5 file
!
! Writes every option to `group`, sorted by its type:
!
! - `group/StringR0`: `engine`, `solverName`, `hybrid_i`,
!   `preconditionOption`, `p_name`, `convergenceIn`, `convergenceType` and
!   `scale`, as the names used in a toml file
! - `group/BoolR0`, `group/IntR0` and `group/RealR0`: all other options,
!   such as `initx_zeros`, `maxIter` and `rtol`
!
! @note
! The number of rows and columns, `comm`, `myRank` and `numProcs` belong
! to one run, so they are not written.
! @endnote
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/Export_test_1.F90)
!
! See also: [[LinSolverOpt_:Import]]

INTERFACE
  MODULE SUBROUTINE obj_Export(obj, hdf5, group)
    CLASS(LinSolverOpt_), INTENT(IN) :: obj
    !! linear solver options
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, open with write permission
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that receives the options
  END SUBROUTINE obj_Export
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Import@HDFMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Read the options from an HDF5 file
!
! Reads the options that [[LinSolverOpt_:Export]] has written to `group`.
! It first deallocates `obj`, so earlier settings disappear.
! An option that is missing in the file keeps its default value.
!
! Examples
!
! - [test 1](|classes|LinSolverOpt/examples/Export_test_1.F90)
!
! See also: [[LinSolverOpt_:Export]]

INTERFACE
  MODULE SUBROUTINE obj_Import(obj, hdf5, group)
    CLASS(LinSolverOpt_), INTENT(INOUT) :: obj
    !! linear solver options
    TYPE(HDF5File_), INTENT(INOUT) :: hdf5
    !! HDF5 file, open with read permission
    CHARACTER(*), INTENT(IN) :: group
    !! path of the group that holds the options
  END SUBROUTINE obj_Import
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE LinSolverOpt_Class
