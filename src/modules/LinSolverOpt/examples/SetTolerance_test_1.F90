!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetTolerance method of LinSolverOpt class
!
! SetTolerance sets atol and rtol; an absent tolerance is unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(engine="NATIVE_SERIAL")

! Test 1: set both tolerances
BLOCK
  REAL(DFP) :: atol

  CALL obj%SetTolerance(atol=1.0E-12_DFP, rtol=1.0E-9_DFP)
  CALL obj%GetParam(atol=atol)
  CALL OK(ABS(atol - 1.0E-12_DFP) .LT. tol, "SetTolerance atol")
  CALL OK(ABS(obj%GetRelativeTolerance() - 1.0E-9_DFP) .LT. tol, &
          "SetTolerance rtol")
END BLOCK

! Test 2: only rtol given, atol unchanged
BLOCK
  REAL(DFP) :: atol

  CALL obj%SetTolerance(rtol=1.0E-4_DFP)
  CALL obj%GetParam(atol=atol)
  CALL OK(ABS(atol - 1.0E-12_DFP) .LT. tol, "SetTolerance keeps atol")
  CALL OK(ABS(obj%GetRelativeTolerance() - 1.0E-4_DFP) .LT. tol, &
          "SetTolerance rtol only")
END BLOCK

! Test 3: only atol given, rtol unchanged
BLOCK
  REAL(DFP) :: atol

  CALL obj%SetTolerance(atol=1.0E-3_DFP)
  CALL obj%GetParam(atol=atol)
  CALL OK(ABS(atol - 1.0E-3_DFP) .LT. tol, "SetTolerance atol only")
  CALL OK(ABS(obj%GetRelativeTolerance() - 1.0E-4_DFP) .LT. tol, &
          "SetTolerance keeps rtol")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
