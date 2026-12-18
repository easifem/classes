!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Default lambda in GetInterpolationPoints of LineH1FE_
!
! The line is [-1, 1] and the order is 3. The points are the
! Gauss-Ultraspherical-Lobatto points, end points first.
! Test 1: without lambda the default is 0.5. This is the Legendre case,
! so the inner points are -1/sqrt(5) and 1/sqrt(5).
! Test 2: lambda = 1 gives the inner points -1/sqrt(6) and 1/sqrt(6).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LineH1LagrangeFE_Class, ONLY: LineH1LagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(LineH1LagrangeFE_) :: obj
REAL(DFP) :: xij(1, 2), points(1, 4), expected(4), a
INTEGER(I4B) :: nrow, ncol

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=3_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

xij(1, :) = [-1.0_DFP, 1.0_DFP]

! Test 1: default lambda
BLOCK
  points = 0.0_DFP
  CALL obj%GetInterpolationPoints( &
    xij=xij, ans=points, nrow=nrow, ncol=ncol, order=[3_I4B], &
    ipType=[TypeInterpolationOpt%GaussUltraSphericalLobatto])
  a = 1.0_DFP / SQRT(5.0_DFP)
  expected = [-1.0_DFP, 1.0_DFP, -a, a]
  CALL OK(nrow .EQ. 1_I4B .AND. ncol .EQ. 4_I4B, "four points")
  CALL OK(ALL(ABS(points(1, 1:4) - expected) .LT. tol), &
          "default lambda: Legendre points")
END BLOCK

! Test 2: lambda = 1
BLOCK
  points = 0.0_DFP
  CALL obj%GetInterpolationPoints( &
    xij=xij, ans=points, nrow=nrow, ncol=ncol, order=[3_I4B], &
    ipType=[TypeInterpolationOpt%GaussUltraSphericalLobatto], &
    lambda=[1.0_DFP])
  a = 1.0_DFP / SQRT(6.0_DFP)
  expected = [-1.0_DFP, 1.0_DFP, -a, a]
  CALL OK(ALL(ABS(points(1, 1:4) - expected) .LT. tol), "lambda = 1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
