!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: The generic Initiate of Lagrange3D_
!
! obj%Initiate builds a Lagrange polynomial from the points xij, from
! the Vandermonde matrix v, or from its LU decomposition and ipiv. All
! three give the same polynomial. The fourth form comes from
! Polynomial3D_ and takes coefficients and degrees.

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

! Test 1: from the points, the second polynomial is x
BLOCK
  CALL obj%Initiate(i=2_I4B, xij=xij, order=1_I4B, varname1="x", &
                    varname2="y", varname3="z", elemType=Tetrahedron)
  CALL OK(ABS(obj%EvalScalar(0.2_DFP, 0.3_DFP, 0.1_DFP) - 0.2_DFP) .LT. tol, &
          "points: L2 = x")
END BLOCK

! Test 2: from the Vandermonde matrix, the third polynomial is y
BLOCK
  CALL obj%Initiate(i=3_I4B, v=v, order=1_I4B, varname1="x", &
                    varname2="y", varname3="z", elemType=Tetrahedron, &
                    isVandermonde=.TRUE.)
  CALL OK(ABS(obj%EvalScalar(0.2_DFP, 0.3_DFP, 0.1_DFP) - 0.3_DFP) .LT. tol, &
          "Vandermonde matrix: L3 = y")
END BLOCK

! Test 3: from the LU decomposition, the second polynomial is x
BLOCK
  CALL GetLU(A=v, IPIV=ipiv, info=info)
  CALL obj%Initiate(i=2_I4B, v=v, ipiv=ipiv, order=1_I4B, &
                    varname1="x", varname2="y", varname3="z", &
                    elemType=Tetrahedron)
  CALL OK(info .EQ. 0, "GetLU gives info = 0")
  CALL OK(ABS(obj%EvalScalar(0.2_DFP, 0.3_DFP, 0.1_DFP) - 0.2_DFP) .LT. tol, &
          "LU decomposition: L2 = x")
END BLOCK

! Test 4: from coefficients and degrees, the polynomial is 2x + 3y
BLOCK
  INTEGER(I4B) :: degree(2, 3)

  degree = 0_I4B
  degree(1, 1) = 1_I4B
  degree(2, 2) = 1_I4B
  CALL obj%Initiate(coeff=[2.0_DFP, 3.0_DFP], degree=degree, &
                    varname1="x", varname2="y", varname3="z")
  CALL OK(ABS(obj%EvalScalar(0.2_DFP, 0.3_DFP, 0.1_DFP) - 1.3_DFP) .LT. tol, &
          "coefficients: 2x + 3y")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
