!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Get the quadrature points of a tetrahedron by order
!
! Tetrahedron_GetQuadraturePoints builds a rule that integrates
! polynomials of degree `order` exactly. On the unit tetrahedron
! (0,0,0), (1,0,0), (0,1,0), (0,0,1):
!
! - the weights add up to the volume 1/6;
! - the integral of x*y*z is 1/720 and the integral of x**2 is 1/60.
!
! Without refelemCoord the rule lies on the reference tetrahedron
! refelemDomain. For "B" its volume is 4/3.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: xij(3, 4)
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

xij(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 4) = [0.0_DFP, 0.0_DFP, 1.0_DFP]

! Test 1: unit tetrahedron, rule of order 4
BLOCK
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP), ALLOCATABLE :: x(:), y(:), z(:), w(:)
  INTEGER(I4B) :: n

  CALL obj%Initiate(isHomogeneous=math%yes, &
                    quadratureType=[ipopt%GaussLegendre], order=[4], &
                    topoType=elemopt%tetrahedron, nsd=3, xidim=3, &
                    refelemDomain="U", refelemCoord=xij)
  CALL obj%Tetrahedron_GetQuadraturePoints(quad=quad)

  n = SIZE(quad%points, 2)
  CALL OK(quad%txi .EQ. 3, "Tetrahedron: txi is 3")
  CALL OK(SIZE(quad%points, 1) .EQ. 4, "Tetrahedron: four rows")
  CALL OK(n .EQ. obj%GetTotalQuadraturePoints(), &
          "Tetrahedron: same count as GetTotalQuadraturePoints")

  x = quad%points(1, 1:n)
  y = quad%points(2, 1:n)
  z = quad%points(3, 1:n)
  w = quad%points(4, 1:n)
  CALL OK(ABS(SUM(w) - 1.0_DFP / 6.0_DFP) .LT. tol, &
          "Tetrahedron: weights add up to 1/6")
  CALL OK(ABS(SUM(w * x * y * z) - 1.0_DFP / 720.0_DFP) .LT. tol, &
          "Tetrahedron: integral of xyz")
  CALL OK(ABS(SUM(w * x**2) - 1.0_DFP / 60.0_DFP) .LT. tol, &
          "Tetrahedron: integral of x**2")
  CALL OK(ALL(x .GE. -tol .AND. y .GE. -tol .AND. z .GE. -tol .AND. &
              x + y + z .LE. 1.0_DFP + tol), &
          "Tetrahedron: points inside")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: without refelemCoord, bi-unit reference tetrahedron
BLOCK
  TYPE(QuadraturePoint_) :: quad
  INTEGER(I4B) :: n

  CALL obj%Initiate(isHomogeneous=math%yes, &
                    quadratureType=[ipopt%GaussLegendre], order=[3], &
                    topoType=elemopt%tetrahedron, nsd=3, xidim=3, &
                    refelemDomain="B")
  CALL obj%Tetrahedron_GetQuadraturePoints(quad=quad)
  n = SIZE(quad%points, 2)
  CALL OK(ABS(SUM(quad%points(4, 1:n)) - 4.0_DFP / 3.0_DFP) .LT. tol, &
          "Tetrahedron: bi-unit volume 4/3")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
