!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing ImportFromToml (toml table) of LinSolverOpt class
!
! The table has the solver options but no precondition table.
! Names are converted to integer codes; missing keys get defaults.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeConvergenceOpt
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE LinSolverOpt_Class, ONLY: scale_jacobi
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LinSolverOpt_) :: obj
TYPE(toml_table) :: table

CALL e%SetQuietMode(math%yes)

CALL set_value(table, "engine", "NATIVE_SERIAL")
CALL set_value(table, "solverName", "gmres")
CALL set_value(table, "convergenceIn", "SOL")
CALL set_value(table, "convergenceType", "ABSOLUTE")
CALL set_value(table, "scale", "JACOBI")
CALL set_value(table, "maxIter", 500_I4B)
CALL set_value(table, "krylovSubspaceSize", 25_I4B)
CALL set_value(table, "rtol", 1.0E-9_DFP)
CALL set_value(table, "atol", 1.0E-11_DFP)
CALL set_value(table, "relativeToRHS", .TRUE.)
CALL set_value(table, "initx_zeros", .FALSE.)

CALL obj%ImportFromToml(table=table)

! Test 1: object is initiated
BLOCK
  CALL OK(obj%IsInitiated(), "ImportFromToml sets isInit")
END BLOCK

! Test 2: names are converted to codes
BLOCK
  INTEGER(I4B) :: convergenceIn, convergenceType

  CALL obj%GetParam(convergenceIn=convergenceIn, &
                    convergenceType=convergenceType)
  CALL OK(obj%GetSolverName() .EQ. TypeSolverNameOpt%gmres, &
          "ImportFromToml solverName")
  CALL OK(convergenceIn .EQ. TypeConvergenceOpt%sol, &
          "ImportFromToml convergenceIn")
  CALL OK(convergenceType .EQ. TypeConvergenceOpt%absolute, &
          "ImportFromToml convergenceType")
  CALL OK(obj%GetScale() .EQ. scale_jacobi, "ImportFromToml scale")
END BLOCK

! Test 3: numbers and flags read from the table
BLOCK
  CHARACTER(128) :: engine
  REAL(DFP) :: atol

  CALL obj%GetParam(engine=engine, atol=atol)
  CALL OK(TRIM(engine) .EQ. "NATIVE_SERIAL", "ImportFromToml engine")
  CALL OK(obj%GetMaxIter() .EQ. 500, "ImportFromToml maxIter")
  CALL OK(obj%GetKrylovSubspaceSize() .EQ. 25, &
          "ImportFromToml krylovSubspaceSize")
  CALL OK(ABS(obj%GetRelativeTolerance() - 1.0E-9_DFP) .LT. tol, &
          "ImportFromToml rtol")
  CALL OK(ABS(atol - 1.0E-11_DFP) .LT. tol, "ImportFromToml atol")
  CALL OK(obj%GetRelativeToRHS(), "ImportFromToml relativeToRHS")
  CALL OK(.NOT. obj%GetInitxZeros(), "ImportFromToml initx_zeros")
END BLOCK

! Test 4: missing keys get their defaults
BLOCK
  LOGICAL(LGT) :: isok

  isok = obj%GetBicgstabEll() .EQ. TypeLinSolverOpt%bicgstab_ell
  CALL OK(isok, "ImportFromToml default bicgstab_ell")
  isok = obj%GetSorOmega() .EQ. TypeLinSolverOpt%sor_omega
  CALL OK(isok, "ImportFromToml default sor_omega")
  isok = obj%GetPreconditionOption() .EQ. TypePrecondOpt%NONE
  CALL OK(isok, "ImportFromToml no precondition table")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
