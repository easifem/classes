!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct one 3D Lagrange polynomial with Lagrange3D
!
! The function Lagrange3D returns the i-th Lagrange polynomial of an
! element. It takes the points xij, the Vandermonde matrix v, or the LU
! factors of v with ipiv. All three forms give the same polynomial.
! On the tetrahedron (0,0,0), (1,0,0), (0,1,0), (0,0,1) of order 1 the
! polynomials are 1 - x - y - z, x, y and z.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GE_LUMethods, ONLY: GetLU
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE Lagrange3D_Class, ONLY: Lagrange3D
USE Lagrange3D_Class, ONLY: Lagrange3D_
USE LagrangePolynomialUtility, ONLY: LagrangeVandermonde
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(3, 4)
TYPE(Lagrange3D_) :: obj

CALL e%SetQuietMode(math%yes)

xij = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
               0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [3, 4])

! Test 1: Lagrange3D(i, xij, ...) on a tetrahedron gives 1 - x - y - z
BLOCK
  obj = Lagrange3D(i=1_I4B, xij=xij, order=1_I4B, varname1="x", &
                   varname2="y", varname3="z", elemType=Tetrahedron)
  CALL OK(ABS(obj%EvalScalar(0.0_DFP, 0.0_DFP, 0.0_DFP) - 1.0_DFP) &
          .LT. tol, "L1(0, 0, 0) = 1")
  CALL OK(ABS(obj%EvalScalar(1.0_DFP, 0.0_DFP, 0.0_DFP)) .LT. tol, &
          "L1(1, 0, 0) = 0")
  CALL OK(ABS(obj%EvalScalar(0.0_DFP, 0.0_DFP, 1.0_DFP)) .LT. tol, &
          "L1(0, 0, 1) = 0")
  CALL OK(ABS(obj%EvalScalar(0.1_DFP, 0.2_DFP, 0.3_DFP) - 0.4_DFP) &
          .LT. tol, "L1(0.1, 0.2, 0.3) = 0.4")
  CALL OK(obj%varname(3)%chars() .EQ. "z", "varname3 is z")
END BLOCK

! Test 2: Lagrange3D(i, v, ..., isVandermonde) gives the same result
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:, :)
  TYPE(Lagrange3D_) :: obj2

  v = LagrangeVandermonde(xij=xij, order=1_I4B, elemType=Tetrahedron)
  obj2 = Lagrange3D(i=1_I4B, v=v, order=1_I4B, varname1="x", &
                    varname2="y", varname3="z", elemType=Tetrahedron, &
                    isVandermonde=.TRUE.)
  CALL OK(ALL(ABS(obj2%GetCoeff() - obj%GetCoeff()) .LT. tol), &
          "Vandermonde form gives the same coefficients")
  CALL obj2%DEALLOCATE()
END BLOCK

! Test 3: Lagrange3D(i, v, order, ipiv, ...) from LU factors
BLOCK
  REAL(DFP), ALLOCATABLE :: v(:, :)
  INTEGER(I4B) :: ipiv(4), info
  TYPE(Lagrange3D_) :: obj3

  v = LagrangeVandermonde(xij=xij, order=1_I4B, elemType=Tetrahedron)
  CALL GetLU(A=v, IPIV=ipiv, info=info)
  obj3 = Lagrange3D(i=1_I4B, v=v, order=1_I4B, ipiv=ipiv, &
                    varname1="x", varname2="y", varname3="z", &
                    elemType=Tetrahedron)
  CALL OK(ALL(ABS(obj3%GetCoeff() - obj%GetCoeff()) .LT. tol), &
          "LU form gives the same coefficients")
  CALL obj3%DEALLOCATE()
END BLOCK

! Test 4: trilinear polynomial on the hexahedron [-1, 1]^3
BLOCK
  REAL(DFP) :: hij(3, 8)
  TYPE(Lagrange3D_) :: h

  hij = RESHAPE([-1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
                 -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, -1.0_DFP, &
                 1.0_DFP, -1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, &
                 1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, &
                 1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP], [3, 8])
  h = Lagrange3D(i=7_I4B, xij=hij, order=1_I4B, varname1="x", &
                 varname2="y", varname3="z", elemType=Hexahedron)
  CALL OK(ABS(h%EvalScalar(1.0_DFP, 1.0_DFP, 1.0_DFP) - 1.0_DFP) &
          .LT. tol, "hexahedron: L7(1, 1, 1) = 1")
  CALL OK(ABS(h%EvalScalar(-1.0_DFP, 1.0_DFP, 1.0_DFP)) .LT. tol, &
          "hexahedron: L7(-1, 1, 1) = 0")
  CALL OK(ABS(h%EvalScalar(0.0_DFP, 0.0_DFP, 0.0_DFP) - 0.125_DFP) &
          .LT. tol, "hexahedron: L7(0, 0, 0) = 0.125")
  CALL h%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
