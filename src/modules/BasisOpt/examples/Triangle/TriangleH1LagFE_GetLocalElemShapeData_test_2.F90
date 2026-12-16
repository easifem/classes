!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Triangle Lagrange shapes when the order is set with anisoOrder

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(ElemShapeData_) :: shapes, facets, isoShapes
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=3_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=math%yes, &
                  quadratureIsOrder=math%yes, quadratureOrder=[6_I4B])

! Test 1: a triangle has one order, so anisoOrder(1) = 3 gives the
! same basis as order 3
BLOCK
  INTEGER(I4B) :: n

  CALL obj%Triangle_GetQuadraturePoints(quad)
  CALL obj%TriangleH1LagFE_GetLocalElemShapeData(elemsd=isoShapes, quad=quad)
  CALL obj%SetAnisotropicOrder(anisoOrder=[3_I4B])
  CALL obj%TriangleH1LagFE_GetLocalElemShapeData(elemsd=shapes, quad=quad)
  n = shapes%nips
  CALL OK(shapes%nns .EQ. 10_I4B, "ten functions")
  CALL OK(ALL(ABS(shapes%N(1:10, 1:n) - isoShapes%N(1:10, 1:n)) &
              .LT. tol), "same values as order 3")
  CALL OK(ALL(ABS(shapes%dNdXi(1:10, 1:2, 1:n) &
                  - isoShapes%dNdXi(1:10, 1:2, 1:n)) .LT. tol), &
          "same gradients as order 3")
END BLOCK

! Test 2: the edge has four functions
BLOCK
  INTEGER(I4B) :: n

  CALL obj%Triangle_GetFacetQuadraturePoints( &
    quad=quad, facetQuad=facetQuad, localFaceNumber=1_I4B)
  CALL obj%TriangleH1LagFE_GetLocalFacetElemShapeData( &
    elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
    localFaceNumber=1_I4B)
  n = facets%nips
  CALL OK(facets%nns .EQ. 4_I4B, "four facet functions")
  CALL OK(ALL(ABS(SUM(facets%N(1:4, 1:n), DIM=1) - 1.0_DFP) .LT. tol), &
          "facet: partition of unity")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
