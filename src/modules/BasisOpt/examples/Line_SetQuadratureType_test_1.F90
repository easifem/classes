!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Line_SetQuadratureType switches to Gauss-Legendre-Lobatto

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: types(3), nrow, ncol, n
REAL(DFP) :: coord(3, 8), xmin, xmax
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, quadratureType=[qp%GaussLegendre], &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[5_I4B])
CALL obj%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)
xmin = coord(1, 1)
xmax = coord(1, 2)

! Test 1: Gauss-Legendre points stay inside the line
BLOCK
  CALL obj%Line_GetQuadraturePoints(quad)
  n = GetTotalQuadraturePoints(quad)
  CALL OK(ALL(quad%points(1, 1:n) .GT. xmin + tol), "GL: above xmin")
  CALL OK(ALL(quad%points(1, 1:n) .LT. xmax - tol), "GL: below xmax")
END BLOCK

! Test 2: Gauss-Legendre-Lobatto points include both end points
BLOCK
  CALL obj%Line_SetQuadratureType( &
    quadratureType=qp%GaussLegendreLobatto)
  CALL obj%GetParam(quadratureType=types)
  CALL obj%Line_GetQuadraturePoints(quad)
  n = GetTotalQuadraturePoints(quad)
  CALL OK(types(1) .EQ. qp%GaussLegendreLobatto, "GLL: type stored")
  CALL OK(ABS(MINVAL(quad%points(1, 1:n)) - xmin) .LT. tol, &
          "GLL: first end point")
  CALL OK(ABS(MAXVAL(quad%points(1, 1:n)) - xmax) .LT. tol, &
          "GLL: second end point")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
