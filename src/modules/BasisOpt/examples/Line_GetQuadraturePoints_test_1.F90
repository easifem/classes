!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Line_GetQuadraturePoints integrates polynomials exactly

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: nrow, ncol, n
REAL(DFP) :: coord(3, 8), a, b, ws(32)
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, quadratureType=[qp%GaussLegendre], &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])
CALL obj%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)
a = coord(1, 1)
b = coord(1, 2)

CALL obj%Line_GetQuadraturePoints(quad)
n = GetTotalQuadraturePoints(quad)
CALL GetQuadratureWeights_(obj=quad, weights=ws, tsize=n)

! Test 1: one reference coordinate per point
BLOCK
  CALL OK(quad%txi .EQ. 1_I4B, "txi is one")
END BLOCK

! Test 2: the weights add up to the length of the line
BLOCK
  CALL OK(ABS(SUM(ws(1:n)) - (b - a)) .LT. tol, "sum of weights")
END BLOCK

! Test 3: x**4 is integrated exactly
BLOCK
  REAL(DFP) :: approx, exact

  approx = SUM(ws(1:n) * quad%points(1, 1:n)**4)
  exact = (b**5 - a**5) / 5.0_DFP
  CALL OK(ABS(approx - exact) .LT. tol, "x**4 is exact")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
