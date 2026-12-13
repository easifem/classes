!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing the Jacobi1D_Pointer constructor

PROGRAM main
USE AbstractOrthopol1D_Class, ONLY: AbstractOrthopol1D_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Jacobi1D_Class, ONLY: Jacobi1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(Jacobi1D_), POINTER :: obj
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Jacobi polynomial of order 2 with alpha = 1, beta = 0
obj => Jacobi1D_Pointer(varname="x", n=2_I4B, alpha=1.0_DFP, &
                        beta=0.0_DFP)

! Test 1: the pointer is associated and has order 2
BLOCK
  CALL OK(ASSOCIATED(obj), "Jacobi1D_Pointer: associated")
  CALL OK(obj%GetOrder() .EQ. 2, "Jacobi1D_Pointer: order is 2")
END BLOCK

! Test 2: P2^(1,0)(x) = (10x^2 + 4x - 2)/4, so P2(0.5) = 0.625
BLOCK
  REAL(DFP) :: val
  val = obj%Eval(0.5_DFP)
  CALL OK(ABS(val - 0.625_DFP) .LT. tol, &
          "Jacobi1D_Pointer: P2(0.5) = 0.625")
END BLOCK

! Test 3: the lower order polynomial keeps alpha and beta
! P1^(1,0)(x) = (3x + 1)/2 has its zero at -1/3
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: jn1
  REAL(DFP), ALLOCATABLE :: z(:)
  jn1 => obj%GetJn1Pointer()
  CALL OK(ASSOCIATED(jn1), "Jacobi1D_Pointer: Jn_1 associated")
  z = jn1%Zeros()
  CALL OK(ABS(z(1) + 1.0_DFP / 3.0_DFP) .LT. tol, &
          "Jacobi1D_Pointer: zero of P1^(1,0) is -1/3")
  NULLIFY (jn1)
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (obj)
END PROGRAM main
