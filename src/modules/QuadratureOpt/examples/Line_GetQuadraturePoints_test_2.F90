!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get the quadrature points of a line without refelemCoord
!
! If refelemCoord was never set, the line follows from refelemDomain:
! [0, 1] for "U" and [-1, 1] for "B". Coordinates set by the caller take
! priority over refelemDomain.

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
TYPE(QuadratureOpt_) :: obj, obj2
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: x0

CALL e%SetQuietMode(math%yes)

x0 = 1.0_DFP / SQRT(3.0_DFP)

CALL obj%Initiate(isHomogeneous=math%yes, &
                  quadratureType=[ipopt%GaussLegendre], nips=[2], &
                  topoType=elemopt%line, nsd=1, xidim=1, &
                  refelemDomain="B")

! Test 1: the biunit line
CALL CheckLine(obj, -1.0_DFP, 1.0_DFP, "biunit")

! Test 2: a new domain takes effect
CALL obj%SetParam(refelemDomain="U")
CALL CheckLine(obj, 0.0_DFP, 1.0_DFP, "unit")

! Test 3: the copy behaves in the same way
CALL obj2%Copy(obj)
CALL CheckLine(obj2, 0.0_DFP, 1.0_DFP, "copy")

! Test 4: both ends of the unit line
BLOCK
  CALL obj%Line_GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                         localFaceNumber=1)
  CALL OK(ABS(quad%points(1, 1)) .LT. tol, "Line: unit, face 1")
  CALL obj%Line_GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                         localFaceNumber=2)
  CALL OK(ABS(quad%points(1, 1) - 1.0_DFP) .LT. tol, "Line: unit, face 2")
END BLOCK

! Test 5: refelemCoord takes priority, also after a new domain
BLOCK
  REAL(DFP) :: xij(1, 2)
  xij(1, :) = [0.0_DFP, 4.0_DFP]
  CALL obj%SetRefElemCoord(refelemCoord=xij)
  CALL CheckLine(obj, 0.0_DFP, 4.0_DFP, "refelemCoord")
  CALL obj%SetParam(refelemDomain="B")
  CALL CheckLine(obj, 0.0_DFP, 4.0_DFP, "refelemCoord, new domain")
END BLOCK

! Test 6: Initiate forgets the old coordinates
CALL obj%Initiate(isHomogeneous=math%yes, &
                  quadratureType=[ipopt%GaussLegendre], nips=[2], &
                  topoType=elemopt%line, nsd=1, xidim=1)
CALL CheckLine(obj, -1.0_DFP, 1.0_DFP, "default domain")

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()

CONTAINS

! Check the two Gauss-Legendre points on the line [a, b]
SUBROUTINE CheckLine(opt, a, b, msg)
  TYPE(QuadratureOpt_), INTENT(INOUT) :: opt
  REAL(DFP), INTENT(IN) :: a, b
  CHARACTER(*), INTENT(IN) :: msg

  REAL(DFP) :: center, half

  center = 0.5_DFP * (a + b)
  half = 0.5_DFP * (b - a)

  CALL opt%Line_GetQuadraturePoints(quad=quad)
  CALL OK(ABS(quad%points(1, 1) - (center - half * x0)) .LT. tol .AND. &
          ABS(quad%points(1, 2) - (center + half * x0)) .LT. tol, &
          "Line: points, "//msg)
  CALL OK(ALL(ABS(quad%points(2, 1:2) - half) .LT. tol), &
          "Line: weights, "//msg)
END SUBROUTINE CheckLine

END PROGRAM main
