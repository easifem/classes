!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetInterpolationPoint method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE RefLine_Class, ONLY: RefLine_
USE RefPoint_Class, ONLY: RefPoint_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
CHARACTER(*), PARAMETER :: bc = "H1"
CHARACTER(*), PARAMETER :: bi = "LagrangeInterpolation"

CALL e%SetQuietMode(math%yes)

! Test 1: order 2 equidistance points on the biunit line, VEFC layout
BLOCK
  TYPE(RefLine_) :: obj
  REAL(DFP), ALLOCATABLE :: x(:, :)

  CALL obj%Initiate(nsd=1, baseContinuity=bc, baseInterpolation=bi)
  x = obj%GetInterpolationPoint(order=2, ipType=Equidistance, &
                                layout="VEFC")

  CALL OK(ALL(SHAPE(x) .EQ. [1, 3]), "line VEFC: shape is [1, 3]")
  CALL OK(MAXVAL(ABS(x(1, :) - [-1.0_DFP, 1.0_DFP, 0.0_DFP])) .LT. tol, &
          "line VEFC: points are -1, 1, 0")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: same points in increasing order
BLOCK
  TYPE(RefLine_) :: obj
  REAL(DFP), ALLOCATABLE :: x(:, :)

  CALL obj%Initiate(nsd=1, baseContinuity=bc, baseInterpolation=bi)
  x = obj%GetInterpolationPoint(order=2, ipType=Equidistance, &
                                layout="INCREASING")

  CALL OK(MAXVAL(ABS(x(1, :) - [-1.0_DFP, 0.0_DFP, 1.0_DFP])) .LT. tol, &
          "line INCREASING: points are -1, 0, 1")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: a point gives one point with 3 zero coordinates
BLOCK
  TYPE(RefPoint_) :: obj
  REAL(DFP), ALLOCATABLE :: x(:, :)

  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  x = obj%GetInterpolationPoint(order=1, ipType=Equidistance, &
                                layout="VEFC")

  CALL OK(ALL(SHAPE(x) .EQ. [3, 1]), "point: shape is [3, 1]")
  CALL OK(MAXVAL(ABS(x)) .LT. tol, "point: coordinates are zero")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
