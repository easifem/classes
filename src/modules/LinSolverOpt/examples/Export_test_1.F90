!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Write the solver options to an HDF5 file and read them back
!
! Every option of obj gets a value that differs from its default. Export
! writes the options, Import reads them into obj2, and all of them must
! be equal. The names of the solver and of the preconditioner are stored
! as text. Every preconditioner name is written and read once.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeConvergenceOpt
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE LinSolverOpt_Class, ONLY: scale_symm_diag
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "LinSolverOpt_Export_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(LinSolverOpt_) :: obj, obj2
TYPE(HDF5File_) :: hdf5

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(engine="LIS_OMP", solverName=TypeSolverNameOpt%BICGSTABL)
obj%hybrid_i = TypeSolverNameOpt%GMRES
obj%preconditionOption = TypePrecondOpt%both
obj%p_name = TypePrecondOpt%saamg
obj%convergenceIn = TypeConvergenceOpt%sol
obj%convergenceType = TypeConvergenceOpt%absolute
obj%scale = scale_symm_diag
obj%relativeToRHS = .NOT. obj%relativeToRHS
obj%initx_zeros = .NOT. obj%initx_zeros
obj%saamg_unsym = .NOT. obj%saamg_unsym
obj%adds = .NOT. obj%adds
obj%maxIter = 101
obj%krylovSubspaceSize = 102
obj%bicgstab_ell = 103
obj%ilu_lfil = 104
obj%ilu_mbloc = 105
obj%ilu_fill = 106
obj%hybrid_maxiter = 107
obj%hybrid_ell = 108
obj%hybrid_restart = 109
obj%is_m = 110
obj%adds_iter = 111
obj%rtol = 0.5_DFP + 1
obj%atol = 0.5_DFP + 2
obj%sor_omega = 0.5_DFP + 3
obj%ilu_droptol = 0.5_DFP + 4
obj%ilu_permtol = 0.5_DFP + 5
obj%ilu_alpha = 0.5_DFP + 6
obj%ssor_omega = 0.5_DFP + 7
obj%hybrid_tol = 0.5_DFP + 8
obj%hybrid_omega = 0.5_DFP + 9
obj%is_alpha = 0.5_DFP + 10
obj%sainv_drop = 0.5_DFP + 11
obj%saamg_theta = 0.5_DFP + 12
obj%iluc_drop = 0.5_DFP + 13
obj%iluc_rate = 0.5_DFP + 14

CALL WriteAndRead()

! Test 1: options stored as text
CALL OK(TRIM(obj2%engine) .EQ. "LIS_OMP", "engine")
CALL OK(obj2%solverName .EQ. obj%solverName, "solverName")
CALL OK(obj2%hybrid_i .EQ. obj%hybrid_i, "hybrid_i")
CALL OK(obj2%preconditionOption .EQ. obj%preconditionOption, &
        "preconditionOption")
CALL OK(obj2%p_name .EQ. obj%p_name, "p_name")
CALL OK(obj2%convergenceIn .EQ. obj%convergenceIn, "convergenceIn")
CALL OK(obj2%convergenceType .EQ. obj%convergenceType, "convergenceType")
CALL OK(obj2%scale .EQ. obj%scale, "scale")

! Test 2: logical options
CALL OK(obj2%isInit, "isInit")
CALL OK(obj2%relativeToRHS .EQV. obj%relativeToRHS, "relativeToRHS")
CALL OK(obj2%initx_zeros .EQV. obj%initx_zeros, "initx_zeros")
CALL OK(obj2%saamg_unsym .EQV. obj%saamg_unsym, "saamg_unsym")
CALL OK(obj2%adds .EQV. obj%adds, "adds")

! Test 3: integer options
CALL OK(obj2%maxIter .EQ. obj%maxIter, "maxIter")
CALL OK(obj2%krylovSubspaceSize .EQ. obj%krylovSubspaceSize, &
        "krylovSubspaceSize")
CALL OK(obj2%bicgstab_ell .EQ. obj%bicgstab_ell, "bicgstab_ell")
CALL OK(obj2%ilu_lfil .EQ. obj%ilu_lfil, "ilu_lfil")
CALL OK(obj2%ilu_mbloc .EQ. obj%ilu_mbloc, "ilu_mbloc")
CALL OK(obj2%ilu_fill .EQ. obj%ilu_fill, "ilu_fill")
CALL OK(obj2%hybrid_maxiter .EQ. obj%hybrid_maxiter, "hybrid_maxiter")
CALL OK(obj2%hybrid_ell .EQ. obj%hybrid_ell, "hybrid_ell")
CALL OK(obj2%hybrid_restart .EQ. obj%hybrid_restart, "hybrid_restart")
CALL OK(obj2%is_m .EQ. obj%is_m, "is_m")
CALL OK(obj2%adds_iter .EQ. obj%adds_iter, "adds_iter")

! Test 4: real options
CALL OK(ABS(obj2%rtol - obj%rtol) .LT. tol, "rtol")
CALL OK(ABS(obj2%atol - obj%atol) .LT. tol, "atol")
CALL OK(ABS(obj2%sor_omega - obj%sor_omega) .LT. tol, "sor_omega")
CALL OK(ABS(obj2%ilu_droptol - obj%ilu_droptol) .LT. tol, "ilu_droptol")
CALL OK(ABS(obj2%ilu_permtol - obj%ilu_permtol) .LT. tol, "ilu_permtol")
CALL OK(ABS(obj2%ilu_alpha - obj%ilu_alpha) .LT. tol, "ilu_alpha")
CALL OK(ABS(obj2%ssor_omega - obj%ssor_omega) .LT. tol, "ssor_omega")
CALL OK(ABS(obj2%hybrid_tol - obj%hybrid_tol) .LT. tol, "hybrid_tol")
CALL OK(ABS(obj2%hybrid_omega - obj%hybrid_omega) .LT. tol, "hybrid_omega")
CALL OK(ABS(obj2%is_alpha - obj%is_alpha) .LT. tol, "is_alpha")
CALL OK(ABS(obj2%sainv_drop - obj%sainv_drop) .LT. tol, "sainv_drop")
CALL OK(ABS(obj2%saamg_theta - obj%saamg_theta) .LT. tol, "saamg_theta")
CALL OK(ABS(obj2%iluc_drop - obj%iluc_drop) .LT. tol, "iluc_drop")
CALL OK(ABS(obj2%iluc_rate - obj%iluc_rate) .LT. tol, "iluc_rate")

! Test 5: every name of a preconditioner
BLOCK
  INTEGER(I4B) :: names(16), ii
  LOGICAL(LGT) :: isok

  names = [TypePrecondOpt%NONE, TypePrecondOpt%jacobi, TypePrecondOpt%ilu, &
           TypePrecondOpt%ssor, TypePrecondOpt%hybrid, TypePrecondOpt%is, &
           TypePrecondOpt%sainv, TypePrecondOpt%saamg, TypePrecondOpt%iluc, &
           TypePrecondOpt%adds, TypePrecondOpt%ilutp, TypePrecondOpt%ilud, &
           TypePrecondOpt%iludp, TypePrecondOpt%ilu0, TypePrecondOpt%iluk, &
           TypePrecondOpt%ilut]
  isok = .TRUE.
  DO ii = 1, SIZE(names)
    obj%p_name = names(ii)
    CALL WriteAndRead()
    isok = isok .AND. (obj2%p_name .EQ. names(ii))
  END DO
  CALL OK(isok, "all preconditioner names")
END BLOCK

! Test 6: a missing option keeps its default value
BLOCK
  TYPE(String) :: strval

  CALL hdf5%Initiate(filename=filename, MODE="NEW")
  CALL hdf5%OPEN()
  strval = "GMRES"
  CALL hdf5%WRITE(dsetname="/opt/StringR0/solverName", vals=strval)
  CALL obj%DEALLOCATE()
  CALL obj2%IMPORT(hdf5=hdf5, group="/opt")
  CALL hdf5%DEALLOCATE()
  CALL OK(obj2%solverName .EQ. TypeSolverNameOpt%GMRES, &
          "missing options: solverName is read")
  CALL OK(obj2%maxIter .EQ. obj%maxIter, "missing options: maxIter")
  CALL OK(TRIM(obj2%engine) .EQ. TRIM(obj%engine), &
          "missing options: engine")
END BLOCK

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()

CONTAINS

! Write obj to a new file and read it into obj2
SUBROUTINE WriteAndRead()
  CALL hdf5%Initiate(filename=filename, MODE="NEW")
  CALL hdf5%OPEN()
  CALL obj%Export(hdf5=hdf5, group="/opt")
  CALL hdf5%DEALLOCATE()

  CALL hdf5%Initiate(filename=filename, MODE="READ")
  CALL hdf5%OPEN()
  CALL obj2%IMPORT(hdf5=hdf5, group="/opt")
  CALL hdf5%DEALLOCATE()
END SUBROUTINE WriteAndRead

END PROGRAM main
