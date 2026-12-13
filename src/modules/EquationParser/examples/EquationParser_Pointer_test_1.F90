!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Build an EquationParser pointer with EquationParser_Pointer
!
! EquationParser_Pointer(funcStr, var) allocates a new parser,
! initiates it and returns a pointer to it. The caller owns the
! parser: call Deallocate, then DEALLOCATE the pointer.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE EquationParser_Class, ONLY: EquationParser_
USE EquationParser_Class, ONLY: EquationParser_Pointer
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(EquationParser_), POINTER :: ptr

CALL e%SetQuietMode(math%yes)

ptr => EquationParser_Pointer(funcStr="sin(t)*a", var=["t", "a"])

! Test 1: the pointer is associated
BLOCK
  CALL OK(ASSOCIATED(ptr), "EquationParser_Pointer: associated")
END BLOCK

! Test 2: the parser evaluates the expression
BLOCK
  REAL(DFP) :: ans
  ans = ptr%Evaluate([0.5_DFP, 2.0_DFP])
  CALL OK(ABS(ans - 2.0_DFP * SIN(0.5_DFP)) .LT. tol, &
          "EquationParser_Pointer: sin(t)*a")
END BLOCK

CALL ptr%DEALLOCATE()
DEALLOCATE (ptr)

END PROGRAM main
