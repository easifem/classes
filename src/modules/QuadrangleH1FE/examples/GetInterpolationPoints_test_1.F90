!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetInterpolationPoints and GetTotalInterpolationPoints of
!   QuadrangleH1FE_
!
! The quadrangle is the unit square [0, 1] x [0, 1].
! Test 1: order 0 returns one point, the centroid (0.5, 0.5).
! Test 2: anisotropic order [1, 2] gives 2 x 3 = 6 equidistant points.
! Every x is 0 or 1. Every y is 0, 0.5 or 1.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE QuadrangleH1LagrangeFE_Class, ONLY: QuadrangleH1LagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(QuadrangleH1LagrangeFE_) :: obj
REAL(DFP) :: xij(2, 4), points(3, 27)
INTEGER(I4B) :: nrow, ncol, count

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

xij(:, 1) = [0.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, 0.0_DFP]
xij(:, 3) = [1.0_DFP, 1.0_DFP]
xij(:, 4) = [0.0_DFP, 1.0_DFP]

! Test 1: order 0 gives the centroid
BLOCK
  points = 0.0_DFP
  CALL obj%GetInterpolationPoints( &
    xij=xij, ans=points, nrow=nrow, ncol=ncol, order=[0_I4B, 0_I4B], &
    ipType=[TypeInterpolationOpt%Equidistance])
  CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 1_I4B, "order 0: one point")
  CALL OK(ALL(ABS(points(1:2, 1) - 0.5_DFP) .LT. tol), &
          "order 0: point is the centroid")
END BLOCK

! Test 2: anisotropic order [1, 2]
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

  count = obj%GetTotalInterpolationPoints( &
          order=[1_I4B, 2_I4B], ipType=[TypeInterpolationOpt%Equidistance])
  CALL OK(count .EQ. 6_I4B, "GetTotalInterpolationPoints: 2 x 3 = 6")

  CALL obj%GetInterpolationPoints( &
    xij=xij, ans=points, nrow=nrow, ncol=ncol, order=[1_I4B, 2_I4B], &
    ipType=[TypeInterpolationOpt%Equidistance, &
            TypeInterpolationOpt%Equidistance])
  CALL OK(ncol .EQ. count, "GetInterpolationPoints: ncol = 6")

  isok = .TRUE.
  DO ii = 1, ncol
    isok = isok .AND. (ABS(points(1, ii)) .LT. tol .OR. &
                       ABS(points(1, ii) - 1.0_DFP) .LT. tol)
    isok = isok .AND. (ABS(points(2, ii)) .LT. tol .OR. &
                       ABS(points(2, ii) - 0.5_DFP) .LT. tol .OR. &
                       ABS(points(2, ii) - 1.0_DFP) .LT. tol)
  END DO
  CALL OK(isok, "anisotropic points: x in {0, 1}, y in {0, 0.5, 1}")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
