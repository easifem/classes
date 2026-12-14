!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a 1D monomial as a pointer
!
! Monomial1D_Pointer(degree, varname) allocates a new Monomial1D_,
! initiates it and returns a pointer to it. The caller owns the target
! and must deallocate it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Monomial1D_Class, ONLY: Monomial1D_
USE Monomial1D_Class, ONLY: Monomial1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(Monomial1D_), POINTER :: ptr

CALL e%SetQuietMode(math%yes)

ptr => Monomial1D_Pointer(degree=3_I4B, varname="x")

! Test 1: the pointer has a target, x^3
CALL OK(ASSOCIATED(ptr), "pointer is associated")
CALL OK(ptr%GetDegree() .EQ. 3_I4B, "degree is 3")
CALL OK(ptr%varname%chars() .EQ. "x", "varname is x")

! Test 2: x^3 at x = 2 is 8
CALL OK(ABS(ptr%Eval(2.0_DFP) - 8.0_DFP) .LT. 1.0E-12_DFP, &
        "value at 2 is 8")

DEALLOCATE (ptr)

END PROGRAM main
