!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Initiate method of LinSolverOpt class
!
! Initiate sets the given options and marks the object initiated.
! Options that are not given keep their default values.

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
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate( &
  engine="NATIVE_SERIAL", solverName=TypeSolverNameOpt%gmres, &
  preconditionOption=TypePrecondOpt%left, p_name=TypePrecondOpt%ilu, &
  maxIter=200, atol=1.0E-10_DFP, rtol=1.0E-6_DFP, &
  convergenceIn=TypeConvergenceOpt%sol, &
  convergenceType=TypeConvergenceOpt%absolute, relativeToRHS=.TRUE., &
  krylovSubspaceSize=30, p_ilu_fill=7)

! Test 1: object is initiated
BLOCK
  CALL OK(obj%IsInitiated(), "Initiate sets isInit")
END BLOCK

! Test 2: given options are stored
BLOCK
  CHARACTER(128) :: engine
  INTEGER(I4B) :: convergenceIn, convergenceType
  REAL(DFP) :: atol
  LOGICAL(LGT) :: relativeToRHS

  CALL obj%GetParam(engine=engine, convergenceIn=convergenceIn, &
                    convergenceType=convergenceType, atol=atol, &
                    relativeToRHS=relativeToRHS)
  CALL OK(TRIM(engine) .EQ. "NATIVE_SERIAL", "Initiate engine")
  CALL OK(obj%GetSolverName() .EQ. TypeSolverNameOpt%gmres, &
          "Initiate solverName")
  CALL OK(obj%GetPreconditionOption() .EQ. TypePrecondOpt%left, &
          "Initiate preconditionOption")
  CALL OK(obj%GetPreconditionName() .EQ. TypePrecondOpt%ilu, &
          "Initiate p_name")
  CALL OK(obj%GetMaxIter() .EQ. 200, "Initiate maxIter")
  CALL OK(ABS(atol - 1.0E-10_DFP) .LT. tol, "Initiate atol")
  CALL OK(ABS(obj%GetRelativeTolerance() - 1.0E-6_DFP) .LT. tol, &
          "Initiate rtol")
  CALL OK(convergenceIn .EQ. TypeConvergenceOpt%sol, &
          "Initiate convergenceIn")
  CALL OK(convergenceType .EQ. TypeConvergenceOpt%absolute, &
          "Initiate convergenceType")
  CALL OK(relativeToRHS, "Initiate relativeToRHS")
  CALL OK(obj%GetKrylovSubspaceSize() .EQ. 30, &
          "Initiate krylovSubspaceSize")
  CALL OK(obj%GetIluFill() .EQ. 7, "Initiate p_ilu_fill")
END BLOCK

! Test 3: options not given keep their defaults
BLOCK
  CALL OK(obj%GetBicgstabEll() .EQ. TypeLinSolverOpt%bicgstab_ell, &
          "Initiate default bicgstab_ell")
  CALL OK(obj%GetScale() .EQ. TypeLinSolverOpt%scale, &
          "Initiate default scale")
  CALL OK(obj%GetInitxZeros() .EQV. TypeLinSolverOpt%initx_zeros, &
          "Initiate default initx_zeros")
  CALL OK(obj%GetHybridI() .EQ. TypeLinSolverOpt%hybrid_i, &
          "Initiate default hybrid_i")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
