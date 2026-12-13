!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a pointer to a 2D Lagrange polynomial
!
! Lagrange2D_Pointer allocates a new Lagrange2D_ and returns a pointer
! to it. It has the same three forms as Lagrange2D: from the points,
! from the Vandermonde matrix, and from the LU factors. The caller
! deallocates the pointer. On the triangle (0,0), (1,0), (0,1) the
! second polynomial is x.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GE_LUMethods, ONLY: GetLU
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle
USE Lagrange2D_Class, ONLY: Lagrange2D_
USE Lagrange2D_Class, ONLY: Lagrange2D_Pointer
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(2, 3)

CALL e%SetQuietMode(math%yes)

xij = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [2, 3])

! Test 1: pointer from the points
BLOCK
  CLASS(Lagrange2D_), POINTER :: ptr

  ptr => Lagrange2D_Pointer(i=2_I4B, xij=xij, order=1_I4B, &
                            varname1="x", varname2="y", elemType=Triangle)
  CALL OK(ASSOCIATED(ptr), "points: pointer is associated")
  CALL OK(ABS(ptr%EvalScalar(0.3_DFP, 0.4_DFP) - 0.3_DFP) .LT. tol, &
          "points: L2(0.3, 0.4) = 0.3")
  CALL ptr%DEALLOCATE()
  DEALLOCATE (ptr)
END BLOCK

! Test 2: pointer from the Vandermonde matrix
BLOCK
  CLASS(Lagrange2D_), POINTER :: ptr
  REAL(DFP), ALLOCATABLE :: v(:, :)

  v = LagrangeVandermonde(xij=xij, order=1_I4B, elemType=Triangle)
  ptr => Lagrange2D_Pointer(i=2_I4B, v=v, order=1_I4B, varname1="x", &
                            varname2="y", elemType=Triangle, &
                            isVandermonde=.TRUE.)
  CALL OK(ASSOCIATED(ptr), "Vandermonde: pointer is associated")
  CALL OK(ABS(ptr%EvalScalar(0.3_DFP, 0.4_DFP) - 0.3_DFP) .LT. tol, &
          "Vandermonde: L2(0.3, 0.4) = 0.3")
  CALL ptr%DEALLOCATE()
  DEALLOCATE (ptr)
END BLOCK

! Test 3: pointer from the LU factors
BLOCK
  CLASS(Lagrange2D_), POINTER :: ptr
  REAL(DFP), ALLOCATABLE :: v(:, :)
  INTEGER(I4B) :: ipiv(3), info

  v = LagrangeVandermonde(xij=xij, order=1_I4B, elemType=Triangle)
  CALL GetLU(A=v, IPIV=ipiv, info=info)
  ptr => Lagrange2D_Pointer(i=2_I4B, v=v, order=1_I4B, ipiv=ipiv, &
                            varname1="x", varname2="y", elemType=Triangle)
  CALL OK(ASSOCIATED(ptr), "LU: pointer is associated")
  CALL OK(ABS(ptr%EvalScalar(0.3_DFP, 0.4_DFP) - 0.3_DFP) .LT. tol, &
          "LU: L2(0.3, 0.4) = 0.3")
  CALL ptr%DEALLOCATE()
  DEALLOCATE (ptr)
END BLOCK

END PROGRAM main
