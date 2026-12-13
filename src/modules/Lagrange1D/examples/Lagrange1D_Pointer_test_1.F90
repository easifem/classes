!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a pointer to a 1D Lagrange polynomial
!
! Lagrange1D_Pointer allocates a new Lagrange1D_ and returns a pointer
! to it. It has the same three forms as Lagrange1D: from the points,
! from the Vandermonde matrix, and from the LU factors. The caller
! deallocates the pointer.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GE_LUMethods, ONLY: GetLU
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE InterpolationUtility, ONLY: VandermondeMatrix
USE Lagrange1D_Class, ONLY: Lagrange1D_
USE Lagrange1D_Class, ONLY: Lagrange1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x(3) = [0.0_DFP, 1.0_DFP, 2.0_DFP]
REAL(DFP), PARAMETER :: ref(3) = [0.0_DFP, 2.0_DFP, -1.0_DFP]
!! coefficients of L2 = x (2 - x)

CALL e%SetQuietMode(math%yes)

! Test 1: pointer from the points
BLOCK
  CLASS(Lagrange1D_), POINTER :: ptr

  ptr => Lagrange1D_Pointer(i=2_I4B, x=x, order=2_I4B, varname="x")
  CALL OK(ASSOCIATED(ptr), "points: pointer is associated")
  CALL OK(ABS(ptr%EvalScalar(1.0_DFP) - 1.0_DFP) .LT. tol, &
          "points: L2(1) = 1")
  CALL OK(ALL(ABS(ptr%GetCoeff() - ref) .LT. tol), &
          "points: coefficients are 0, 2, -1")
  CALL ptr%DEALLOCATE()
  DEALLOCATE (ptr)
END BLOCK

! Test 2: pointer from the Vandermonde matrix
BLOCK
  CLASS(Lagrange1D_), POINTER :: ptr
  REAL(DFP) :: v(3, 3)

  v = VandermondeMatrix(order=2_I4B, x=x)
  ptr => Lagrange1D_Pointer(i=2_I4B, v=v, order=2_I4B, varname="x")
  CALL OK(ASSOCIATED(ptr), "Vandermonde: pointer is associated")
  CALL OK(ALL(ABS(ptr%GetCoeff() - ref) .LT. tol), &
          "Vandermonde: coefficients are 0, 2, -1")
  CALL ptr%DEALLOCATE()
  DEALLOCATE (ptr)
END BLOCK

! Test 3: pointer from the LU factors
BLOCK
  CLASS(Lagrange1D_), POINTER :: ptr
  REAL(DFP) :: v(3, 3)
  INTEGER(I4B) :: ipiv(3), info

  v = VandermondeMatrix(order=2_I4B, x=x)
  CALL GetLU(A=v, IPIV=ipiv, info=info)
  ptr => Lagrange1D_Pointer(i=2_I4B, v=v, order=2_I4B, ipiv=ipiv, &
                            varname="x")
  CALL OK(ASSOCIATED(ptr), "LU: pointer is associated")
  CALL OK(ALL(ABS(ptr%GetCoeff() - ref) .LT. tol), &
          "LU: coefficients are 0, 2, -1")
  CALL ptr%DEALLOCATE()
  DEALLOCATE (ptr)
END BLOCK

END PROGRAM main
