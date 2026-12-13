!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Count the interpolation points of a triangle
!
! GetTotalInterpolationPoints is implemented by the child class. For a
! triangle of order p it returns (p+1)(p+2)/2. The count does not depend
! on the stored order of the element. It also matches the number of
! points from GetInterpolationPoints.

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
TYPE(TriangleH1LagrangeFE_) :: obj
INTEGER(I4B) :: p, count, ipType(1)

CALL e%SetQuietMode(math%yes)

ipType(1) = TypeInterpolationOpt%Equidistance

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

! Test 1: (p+1)(p+2)/2 points for p = 1, ..., 4
BLOCK
  LOGICAL :: isok
  isok = .TRUE.
  DO p = 1, 4
    count = obj%GetTotalInterpolationPoints(order=[p], ipType=ipType)
    isok = isok .AND. (count .EQ. (p + 1) * (p + 2) / 2)
  END DO
  CALL OK(isok, "count is (p+1)(p+2)/2")
END BLOCK

! Test 2: same count as GetInterpolationPoints
BLOCK
  REAL(DFP) :: xij(2, 3), points(3, 15)
  INTEGER(I4B) :: nrow, ncol
  xij(:, 1) = [0.0_DFP, 0.0_DFP]
  xij(:, 2) = [1.0_DFP, 0.0_DFP]
  xij(:, 3) = [0.0_DFP, 1.0_DFP]
  count = obj%GetTotalInterpolationPoints(order=[3_I4B], ipType=ipType)
  CALL obj%GetInterpolationPoints(xij=xij, ans=points, nrow=nrow, &
                                  ncol=ncol, order=[3_I4B], &
                                  ipType=ipType)
  CALL OK(ncol .EQ. count, "order 3: matches GetInterpolationPoints")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
