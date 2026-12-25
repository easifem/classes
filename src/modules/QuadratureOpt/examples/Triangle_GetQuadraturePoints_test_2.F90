!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Get the quadrature points of a triangle without refelemCoord
!
! If refelemCoord was never set, the triangle follows from refelemDomain.
! The unit triangle ("U") has the vertices (0,0), (1,0), (0,1) and the
! area 1/2. The biunit triangle ("B") has the vertices (-1,-1), (1,-1),
! (-1,1) and the area 2.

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
                  quadratureType=[ipopt%GaussLegendre], order=[2], &
                  topoType=elemopt%triangle, nsd=2, xidim=2, &
                  refelemDomain="U")

! Test 1: the unit triangle; the integral of x is 1/6
CALL obj%Triangle_GetQuadraturePoints(quad=quad)
CALL OK(ABS(SUM(quad%points(3, :)) - 0.5_DFP) .LT. tol, &
        "Triangle: unit, area")
CALL OK(ABS(SUM(quad%points(3, :) * quad%points(1, :)) &
            - 1.0_DFP / 6.0_DFP) .LT. tol, "Triangle: unit, integral of x")

! Test 2: edge 2 of the unit triangle lies on x + y = 1
CALL obj%Triangle_GetFacetQuadraturePoints(quad=quad, &
                                           facetQuad=facetQuad, &
                                           localFaceNumber=2)
CALL OK(ALL(ABS(quad%points(1, 1:quad%ncol) &
                + quad%points(2, 1:quad%ncol) - 1.0_DFP) .LT. tol), &
        "Triangle: unit, edge 2")

! Test 3: the biunit triangle; the integral of x is -2/3
CALL obj%SetParam(refelemDomain="B")
CALL obj%Triangle_GetQuadraturePoints(quad=quad)
CALL OK(ABS(SUM(quad%points(3, :)) - 2.0_DFP) .LT. tol, &
        "Triangle: biunit, area")
CALL OK(ABS(SUM(quad%points(3, :) * quad%points(1, :)) &
            + 2.0_DFP / 3.0_DFP) .LT. tol, &
        "Triangle: biunit, integral of x")

CALL obj%DEALLOCATE()
END PROGRAM main
