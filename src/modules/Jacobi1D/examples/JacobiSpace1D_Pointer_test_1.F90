!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing the JacobiSpace1D_Pointer constructor

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D_
USE JacobiSpace1D_Class, ONLY: JacobiSpace1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(JacobiSpace1D_), POINTER :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

obj => JacobiSpace1D_Pointer(alpha=0.5_DFP, beta=-0.5_DFP)

! Test 1: the pointer is associated
BLOCK
  CALL OK(ASSOCIATED(obj), "JacobiSpace1D_Pointer: associated")
END BLOCK

! Test 2: the constructor stores alpha and beta
BLOCK
  REAL(DFP) :: param(2)
  param = obj%GetParam()
  CALL OK(ALL(ABS(param - [0.5_DFP, -0.5_DFP]) .LT. tol), &
          "JacobiSpace1D_Pointer: alpha = 0.5, beta = -0.5")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
