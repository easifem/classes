!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Get the quadrature points of a hexahedron by order
!
! Hexahedron_GetQuadraturePoints builds a tensor product of three line
! rules. In direction k the line rule integrates polynomials of degree
! order(k) exactly.
!
! - On the biunit cube [-1, 1]**3 the weights add up to 8, and the
!   integral of x**2 * y**2 * z**2 is (2/3)**3 = 8/27.
! - With orders 1, 2 and 4 the rule integrates y**2 * z**4 exactly; the
!   integral is 2 * (2/3) * (2/5) = 8/15.
! - On the box [0, 2] x [0, 1] x [0, 3] (refelemCoord) the weights add
!   up to the volume 6, and the integral of x is 6.
! - With refelemDomain "U" and no refelemCoord, the rule lies on the
!   unit cube; the weights add up to 1.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: QuadratureNumber_Hexahedron
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: gl = ipopt%GaussLegendre
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: biunit cube, rule of order 2 in every direction
BLOCK
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP), ALLOCATABLE :: x(:), y(:), z(:), w(:)
  INTEGER(I4B) :: n

  CALL obj%Initiate(isHomogeneous=math%yes, quadratureType=[gl], &
                    order=[2], topoType=elemopt%hexahedron, nsd=3, &
                    xidim=3, refelemDomain="B")
  CALL obj%Hexahedron_GetQuadraturePoints(quad=quad)

  n = SIZE(quad%points, 2)
  CALL OK(quad%txi .EQ. 3, "Hexahedron: txi is 3")
  CALL OK(SIZE(quad%points, 1) .EQ. 4, "Hexahedron: four rows")
  CALL OK(n .EQ. PRODUCT(QuadratureNumber_Hexahedron( &
                         p=2, q=2, r=2, quadType1=gl, quadType2=gl, &
                         quadType3=gl)), &
          "Hexahedron: number of points of order 2")
  CALL OK(n .EQ. obj%GetTotalQuadraturePoints(), &
          "Hexahedron: same count as GetTotalQuadraturePoints")

  x = quad%points(1, 1:n)
  y = quad%points(2, 1:n)
  z = quad%points(3, 1:n)
  w = quad%points(4, 1:n)
  CALL OK(ABS(SUM(w) - 8.0_DFP) .LT. tol, "Hexahedron: weights add up to 8")
  CALL OK(ABS(SUM(w * x**2 * y**2 * z**2) - 8.0_DFP / 27.0_DFP) .LT. tol, &
          "Hexahedron: integral of x**2 y**2 z**2")
  CALL OK(ALL(ABS(quad%points(1:3, 1:n)) .LE. 1.0_DFP + tol), &
          "Hexahedron: points inside")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: one order per direction
BLOCK
  TYPE(QuadraturePoint_) :: quad
  INTEGER(I4B) :: n, nips(3)

  CALL obj%Initiate(isHomogeneous=math%no, quadratureType=[gl, gl, gl], &
                    order=[1, 2, 4], topoType=elemopt%hexahedron, nsd=3, &
                    xidim=3, refelemDomain="B")
  CALL obj%Hexahedron_GetQuadraturePoints(quad=quad)

  n = SIZE(quad%points, 2)
  nips = QuadratureNumber_Hexahedron(p=1, q=2, r=4, quadType1=gl, &
                                     quadType2=gl, quadType3=gl)
  CALL OK(n .EQ. PRODUCT(nips), "Hexahedron: anisotropic number of points")
  CALL OK(nips(1) .LT. nips(3), "Hexahedron: more points in z than in x")
  CALL OK(n .EQ. obj%GetTotalQuadraturePoints(), &
          "Hexahedron: anisotropic, same count as GetTotalQuadraturePoints")
  CALL OK(ABS(SUM(quad%points(4, 1:n) * quad%points(2, 1:n)**2 &
                  * quad%points(3, 1:n)**4) - 8.0_DFP / 15.0_DFP) .LT. tol, &
          "Hexahedron: integral of y**2 z**4")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: box [0, 2] x [0, 1] x [0, 3] given by refelemCoord
BLOCK
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: xij(3, 8)
  INTEGER(I4B) :: n

  xij(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  xij(:, 2) = [2.0_DFP, 0.0_DFP, 0.0_DFP]
  xij(:, 3) = [2.0_DFP, 1.0_DFP, 0.0_DFP]
  xij(:, 4) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
  xij(:, 5) = [0.0_DFP, 0.0_DFP, 3.0_DFP]
  xij(:, 6) = [2.0_DFP, 0.0_DFP, 3.0_DFP]
  xij(:, 7) = [2.0_DFP, 1.0_DFP, 3.0_DFP]
  xij(:, 8) = [0.0_DFP, 1.0_DFP, 3.0_DFP]

  CALL obj%Initiate(isHomogeneous=math%yes, quadratureType=[gl], &
                    order=[2], topoType=elemopt%hexahedron, nsd=3, &
                    xidim=3, refelemDomain="B", refelemCoord=xij)
  CALL obj%Hexahedron_GetQuadraturePoints(quad=quad)

  n = SIZE(quad%points, 2)
  CALL OK(ABS(SUM(quad%points(4, 1:n)) - 6.0_DFP) .LT. tol, &
          "Hexahedron: box, weights add up to the volume 6")
  CALL OK(ABS(SUM(quad%points(4, 1:n) * quad%points(1, 1:n)) - 6.0_DFP) &
          .LT. tol, "Hexahedron: box, integral of x")
  CALL OK(ALL(quad%points(1, 1:n) .GE. -tol .AND. &
              quad%points(1, 1:n) .LE. 2.0_DFP + tol .AND. &
              quad%points(3, 1:n) .LE. 3.0_DFP + tol), &
          "Hexahedron: box, points inside")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: unit cube from refelemDomain
BLOCK
  TYPE(QuadraturePoint_) :: quad
  INTEGER(I4B) :: n

  CALL obj%Initiate(isHomogeneous=math%yes, quadratureType=[gl], &
                    order=[3], topoType=elemopt%hexahedron, nsd=3, &
                    xidim=3, refelemDomain="U")
  CALL obj%Hexahedron_GetQuadraturePoints(quad=quad)

  n = SIZE(quad%points, 2)
  CALL OK(ABS(SUM(quad%points(4, 1:n)) - 1.0_DFP) .LT. tol, &
          "Hexahedron: unit cube, weights add up to 1")
  CALL OK(ALL(quad%points(1:3, 1:n) .GE. -tol .AND. &
              quad%points(1:3, 1:n) .LE. 1.0_DFP + tol), &
          "Hexahedron: unit cube, points inside")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
