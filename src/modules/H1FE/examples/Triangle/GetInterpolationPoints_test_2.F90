!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: Default lambda in GetInterpolationPoints of TriangleH1FE_
!
! The default lambda is 0.5, which is the Legendre case.
! Test 1: without lambda the ultraspherical points of order 3 are the
! Gauss-Legendre-Lobatto points.
! Test 2: they are also the points for lambda = 0.5.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(TriangleH1LagrangeFE_) :: obj
REAL(DFP) :: xij(2, 3), points(2, 10), expected(2, 10)
INTEGER(I4B) :: nrow, ncol

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=3_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [3.0_DFP, 0.0_DFP]
xij(:, 3) = [0.0_DFP, 3.0_DFP]

points = 0.0_DFP
CALL obj%GetInterpolationPoints( &
  xij=xij, ans=points, nrow=nrow, ncol=ncol, order=[3_I4B], &
  ipType=[TypeInterpolationOpt%GaussUltraSphericalLobatto])
CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 10_I4B, "ten points")

! Test 1: the default gives the Legendre points
BLOCK
  expected = 0.0_DFP
  CALL obj%GetInterpolationPoints( &
    xij=xij, ans=expected, nrow=nrow, ncol=ncol, order=[3_I4B], &
    ipType=[TypeInterpolationOpt%GaussLegendreLobatto])
  CALL OK(ALL(ABS(points - expected) .LT. tol), &
          "default lambda: Legendre points")
END BLOCK

! Test 2: the default is lambda = 0.5
BLOCK
  expected = 0.0_DFP
  CALL obj%GetInterpolationPoints( &
    xij=xij, ans=expected, nrow=nrow, ncol=ncol, order=[3_I4B], &
    ipType=[TypeInterpolationOpt%GaussUltraSphericalLobatto], &
    lambda=[0.5_DFP])
  CALL OK(ALL(ABS(points - expected) .LT. tol), &
          "default lambda: same as lambda = 0.5")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
