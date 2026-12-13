!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Quadrangle_GetFacetQuadraturePoints puts points on one edge

PROGRAM main
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: GetTotalQuadraturePoints
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(QuadraturePoint_) :: quad, facetQuad
INTEGER(I4B) :: n, nf
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])

! Test 1: edge 2 of the bi-unit square is x = 1
BLOCK
  CALL obj%Quadrangle_GetFacetQuadraturePoints( &
    quad=quad, facetQuad=facetQuad, localFaceNumber=2_I4B)
  n = GetTotalQuadraturePoints(quad)
  nf = GetTotalQuadraturePoints(facetQuad)
  CALL OK(n .GT. 0_I4B .AND. n .EQ. nf, "edge 2: point counts")
  CALL OK(ALL(ABS(quad%points(1, 1:n) - 1.0_DFP) .LT. tol), &
          "edge 2: x is one")
END BLOCK

! Test 2: edge 4 of the bi-unit square is x = -1
BLOCK
  CALL obj%Quadrangle_GetFacetQuadraturePoints( &
    quad=quad, facetQuad=facetQuad, localFaceNumber=4_I4B)
  n = GetTotalQuadraturePoints(quad)
  CALL OK(ALL(ABS(quad%points(1, 1:n) + 1.0_DFP) .LT. tol), &
          "edge 4: x is minus one")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
