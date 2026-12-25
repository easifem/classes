!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get the quadrature points of a quadrangle without refelemCoord
!
! If refelemCoord was never set, the quadrangle follows from
! refelemDomain: the square [0, 1] x [0, 1] for "U" and the square
! [-1, 1] x [-1, 1] for "B".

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
TYPE(QuadraturePoint_) :: quad, facetQuad

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(isHomogeneous=math%yes, &
                  quadratureType=[ipopt%GaussLegendre], nips=[2], &
                  topoType=elemopt%quadrangle, nsd=2, xidim=2, &
                  refelemDomain="B")

! Test 1: the biunit square; the integral of x**2 * y**2 is 4/9
CALL obj%Quadrangle_GetQuadraturePoints(quad=quad)
CALL OK(ABS(SUM(quad%points(3, :)) - 4.0_DFP) .LT. tol, &
        "Quadrangle: biunit, area")
CALL OK(ABS(SUM(quad%points(3, :) * quad%points(1, :)**2 &
                * quad%points(2, :)**2) - 4.0_DFP / 9.0_DFP) .LT. tol, &
        "Quadrangle: biunit, integral")

! Test 2: edge 1 of the biunit square lies on y = -1
CALL obj%Quadrangle_GetFacetQuadraturePoints(quad=quad, &
                                             facetQuad=facetQuad, &
                                             localFaceNumber=1)
CALL OK(ALL(ABS(quad%points(2, 1:quad%ncol) + 1.0_DFP) .LT. tol), &
        "Quadrangle: biunit, edge 1")

! Test 3: the unit square; the integral of x**2 * y**2 is 1/9
CALL obj%SetParam(refelemDomain="U")
CALL obj%Quadrangle_GetQuadraturePoints(quad=quad)
CALL OK(ABS(SUM(quad%points(3, :)) - 1.0_DFP) .LT. tol, &
        "Quadrangle: unit, area")
CALL OK(ABS(SUM(quad%points(3, :) * quad%points(1, :)**2 &
                * quad%points(2, :)**2) - 1.0_DFP / 9.0_DFP) .LT. tol, &
        "Quadrangle: unit, integral")

CALL obj%DEALLOCATE()
END PROGRAM main
