!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Allocate an ultraspherical space with the pointer constructor
!
! The function UltrasphericalSpace1D_Pointer(lambda) allocates a new
! space and returns a pointer to it. The caller deallocates it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_
USE UltrasphericalSpace1D_Class, ONLY: UltrasphericalSpace1D_Pointer
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: the pointer is associated and holds lambda
BLOCK
  CLASS(UltrasphericalSpace1D_), POINTER :: ptr
  ptr => NULL()
  ptr => UltrasphericalSpace1D_Pointer(lambda=1.5_DFP)
  CALL OK(ASSOCIATED(ptr), "pointer is associated")
  CALL OK(ABS(ptr%GetParam() - 1.5_DFP) .LT. tol, "lambda is 1.5")
  CALL ptr%DEALLOCATE()
  DEALLOCATE (ptr)
END BLOCK

END PROGRAM main
