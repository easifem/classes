!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetNodeCoord method of AbstractRefElement class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE RefLine_Class, ONLY: RefLine_
USE RefQuadrangle_Class, ONLY: RefQuadrangle_
USE RefTriangle_Class, ONLY: RefTriangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
CHARACTER(*), PARAMETER :: bc = "H1"
CHARACTER(*), PARAMETER :: bi = "LagrangeInterpolation"

CALL e%SetQuietMode(math%yes)

! Test 1: line nodes are -1 and 1
BLOCK
  TYPE(RefLine_) :: obj
  REAL(DFP), ALLOCATABLE :: xij(:, :)

  CALL obj%Initiate(nsd=1, baseContinuity=bc, baseInterpolation=bi)
  xij = obj%GetNodeCoord()
  CALL OK(MAXVAL(ABS(xij(1, :) - [-1.0_DFP, 1.0_DFP])) .LT. tol, &
          "line: nodes are -1 and 1")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: Lagrange triangle is the unit triangle
BLOCK
  TYPE(RefTriangle_) :: obj
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: ans(2, 3)

  ans(:, 1) = [0.0_DFP, 0.0_DFP]
  ans(:, 2) = [1.0_DFP, 0.0_DFP]
  ans(:, 3) = [0.0_DFP, 1.0_DFP]
  CALL obj%Initiate(nsd=2, baseContinuity=bc, baseInterpolation=bi)
  xij = obj%GetNodeCoord()
  CALL OK(MAXVAL(ABS(xij - ans)) .LT. tol, "triangle: unit triangle")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: quadrangle is the biunit square
BLOCK
  TYPE(RefQuadrangle_) :: obj
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  REAL(DFP) :: ans(2, 4)

  ans(1, :) = [-1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP]
  ans(2, :) = [-1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP]
  CALL obj%Initiate(nsd=2, baseContinuity=bc, baseInterpolation=bi)
  xij = obj%GetNodeCoord()
  CALL OK(MAXVAL(ABS(xij - ans)) .LT. tol, "quadrangle: biunit square")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
