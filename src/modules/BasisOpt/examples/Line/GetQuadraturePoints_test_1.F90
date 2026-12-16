!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Exercise Line_GetQuadraturePoints

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad, traceQuad, facetQuad
INTEGER(I4B) :: orders(3), types(3), count, iface, nrow, ncol
REAL(DFP) :: coord(3, 8)
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)
CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, isBrokenSpace=math%no, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

CALL obj%Line_SetQuadratureOrder(order=8_I4B)
CALL obj%GetParam(quadratureOrder=orders, quadratureType=types)
CALL OK(orders(1) .EQ. 8_I4B, "Quadrature accuracy")

CALL obj%Line_SetQuadratureType(quadratureType=types(1))
CALL obj%Line_GetQuadraturePoints(quad)
count = GetTotalQuadraturePoints(quad)
CALL OK(count .EQ. obj%GetTotalQuadraturePoints(), "Quadrature count")
CALL OK(count .GT. 0_I4B, "Nonempty quadrature")

CALL obj%Line_GetFacetQuadraturePoints( &
  quad=traceQuad, facetQuad=facetQuad, localFaceNumber=1_I4B)
CALL OK(GetTotalQuadraturePoints(facetQuad) .GT. 0_I4B, "Facet quadrature")

! Each facet is one end point with weight 1
CALL obj%GetRefElemCoord(ans=coord, nrow=nrow, ncol=ncol)
DO iface = 1, 2
  CALL obj%Line_GetFacetQuadraturePoints( &
    quad=traceQuad, facetQuad=facetQuad, localFaceNumber=iface)
  CALL OK(GetTotalQuadraturePoints(traceQuad) .EQ. 1_I4B, &
          "One point in the cell coordinates")
  CALL OK(GetTotalQuadraturePoints(facetQuad) .EQ. 1_I4B, &
          "One point in the facet coordinates")
  CALL OK(ABS(traceQuad%points(1, 1) - coord(1, iface)) .LT. tol, &
          "The point is the end point")
  CALL OK(ABS(traceQuad%points(2, 1) - 1.0_DFP) .LT. tol, "Cell weight")
  CALL OK(ABS(facetQuad%points(2, 1) - 1.0_DFP) .LT. tol, "Facet weight")
END DO
CALL obj%DEALLOCATE()
END PROGRAM main
