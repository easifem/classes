!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a 3D Lagrange polynomial from LU factors
!
! obj%Initiate3(i, v, ipiv, order, varname1, varname2, varname3,
! elemType) sets obj to the i-th Lagrange polynomial. v and ipiv are
! the LU factors of the Vandermonde matrix, from GetLU. One
! factorization serves all polynomials of the element.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GE_LUMethods, ONLY: GetLU
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE Lagrange3D_Class, ONLY: Lagrange3D_
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(3, 4)
REAL(DFP), ALLOCATABLE :: v(:, :)
INTEGER(I4B) :: ipiv(4), info
TYPE(Lagrange3D_) :: obj

CALL e%SetQuietMode(math%yes)

xij = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
               0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [3, 4])
v = LagrangeVandermonde(xij=xij, order=1_I4B, elemType=Tetrahedron)
CALL GetLU(A=v, IPIV=ipiv, info=info)

! Test 1: the LU factorization succeeds
CALL OK(info .EQ. 0, "GetLU gives info = 0")

! Test 2: each polynomial is 1 at its own point and 0 at the others
BLOCK
  INTEGER(I4B) :: ii, jj
  REAL(DFP) :: val
  LOGICAL :: isok

  isok = .TRUE.
  DO ii = 1, 4
    CALL obj%Initiate3(i=ii, v=v, ipiv=ipiv, order=1_I4B, &
                       varname1="x", varname2="y", varname3="z", &
                       elemType=Tetrahedron)
    DO jj = 1, 4
      val = obj%EvalScalar(xij(1, jj), xij(2, jj), xij(3, jj))
      IF (ii .EQ. jj) THEN
        isok = isok .AND. ABS(val - 1.0_DFP) .LT. tol
      ELSE
        isok = isok .AND. ABS(val) .LT. tol
      END IF
    END DO
  END DO
  CALL OK(isok, "Li(xj) = delta_ij")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
