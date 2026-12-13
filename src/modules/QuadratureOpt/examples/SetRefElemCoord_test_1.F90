!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the coordinates of the reference element
!
! SetRefElemCoord copies refelemCoord (at most 3 rows and 8 columns)
! into the object. The Get...QuadraturePoints methods map the points
! to this element. This test reads the coordinates back through the
! points of a line rule.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(QuadratureOpt_) :: obj
TYPE(QuadraturePoint_) :: quad
REAL(DFP) :: x0

CALL e%SetQuietMode(math%yes)

x0 = 1.0_DFP / SQRT(3.0_DFP)

CALL obj%Initiate(isHomogeneous=math%yes, &
                  quadratureType=[ipopt%GaussLegendre], nips=[2], &
                  topoType=elemopt%line, nsd=1, xidim=1)

! Test 1: the segment [-1, 1]
BLOCK
  REAL(DFP) :: xij(1, 2)
  xij(1, :) = [-1.0_DFP, 1.0_DFP]
  CALL obj%SetRefElemCoord(refelemCoord=xij)
  CALL obj%Line_GetQuadraturePoints(quad=quad)
  CALL OK(ABS(quad%points(1, 2) - x0) .LT. tol, &
          "SetRefElemCoord: segment [-1, 1]")
END BLOCK

! Test 2: the segment [0, 4]; the points move to 2 -+ 2/sqrt(3)
BLOCK
  REAL(DFP) :: xij(1, 2)
  xij(1, :) = [0.0_DFP, 4.0_DFP]
  CALL obj%SetRefElemCoord(refelemCoord=xij)
  CALL obj%Line_GetQuadraturePoints(quad=quad)
  CALL OK(ABS(quad%points(1, 1) - (2.0_DFP - 2.0_DFP * x0)) .LT. tol, &
          "SetRefElemCoord: segment [0, 4], first point")
  CALL OK(ABS(quad%points(1, 2) - (2.0_DFP + 2.0_DFP * x0)) .LT. tol, &
          "SetRefElemCoord: segment [0, 4], second point")
END BLOCK

! Test 3: without refelemCoord nothing changes
BLOCK
  CALL obj%SetRefElemCoord()
  CALL obj%Line_GetQuadraturePoints(quad=quad)
  CALL OK(ABS(quad%points(1, 2) - (2.0_DFP + 2.0_DFP * x0)) .LT. tol, &
          "SetRefElemCoord: absent argument")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
