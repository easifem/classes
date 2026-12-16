!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Exercise LineH1HieFE_GetLocalFacetElemShapeData

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BasisOpt_Class, ONLY: BasisOpt_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
TYPE(ElemShapeData_) :: shapes, facets
TYPE(QuadraturePoint_) :: quad, facetQuad
INTEGER(I4B) :: iface
REAL(DFP) :: expected(3)
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                  baseContinuity="H1", baseInterpolation="Hierarchy", &
                  cellOrder=[2_I4B], tcell=1_I4B, &
                  cellOrient=[1_I4B], &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

CALL obj%LineH1HieFE_GetLocalFacetElemShapeData( &
  elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
  localFaceNumber=1_I4B)
CALL OK(facets%nips .GT. 0_I4B, "Point-facet shape data populated")

! At an end point only the function of that vertex is not zero
DO iface = 1, 2
  CALL obj%LineH1HieFE_GetLocalFacetElemShapeData( &
    elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
    localFaceNumber=iface)
  expected = 0.0_DFP
  expected(iface) = 1.0_DFP
  CALL OK(shapes%nns .EQ. 3_I4B, "Number of cell functions")
  CALL OK(shapes%nips .EQ. 1_I4B, "One point in the cell")
  CALL OK(ALL(ABS(shapes%N(1:3, 1) - expected) .LT. tol), "Cell values")
  CALL OK(facets%nns .EQ. 1_I4B, "One facet function")
  CALL OK(ABS(facets%N(1, 1) - 1.0_DFP) .LT. tol, "Facet value")
  CALL OK(ABS(facets%ws(1) - 1.0_DFP) .LT. tol, "Facet weight")
END DO
CALL obj%DEALLOCATE()
END PROGRAM main
