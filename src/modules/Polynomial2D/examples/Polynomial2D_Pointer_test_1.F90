!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Allocate a 2D polynomial and return a pointer to it
!
! Polynomial2D_Pointer allocates a new Polynomial2D_ and initiates it.
! The caller owns the memory and deallocates it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial2D_Class, ONLY: Polynomial2D_
USE Polynomial2D_Class, ONLY: Polynomial2D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: p = 1 + x y^2
BLOCK
  CLASS(Polynomial2D_), POINTER :: ptr
  INTEGER(I4B) :: degree(2, 2)

  degree(:, 1) = [0, 1]
  degree(:, 2) = [0, 2]
  ptr => Polynomial2D_Pointer(coeff=[1.0_DFP, 1.0_DFP], &
                              degree=degree, varname1="x", varname2="y")

  CALL OK(ASSOCIATED(ptr), "associated")
  CALL OK(ALL(ptr%GetDegree() .EQ. degree), "degree")
  ! p(2, 3) = 1 + 18 = 19
  CALL OK(ABS(ptr%EvalScalar(x=2.0_DFP, y=3.0_DFP) - 19.0_DFP) &
          .LT. tol, "value at (2, 3)")

  CALL ptr%DEALLOCATE()
  DEALLOCATE (ptr)
END BLOCK

END PROGRAM main
