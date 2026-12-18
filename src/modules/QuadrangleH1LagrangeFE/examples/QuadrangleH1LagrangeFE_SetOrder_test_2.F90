!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: SetOrder of QuadrangleH1LagrangeFE_ with direction orders
!
! An element of order p in x and q in y has (p + 1)(q + 1) DOFs.
! Test 1: anisoOrder sets both directions, also in the shape functions.
! Test 2: an isotropic order replaces the anisotropic order.
! Test 3: cellOrder alone sets both directions.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadrangleH1LagrangeFE_Class, ONLY: FE_ => QuadrangleH1LagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(FE_) :: obj
TYPE(ElemShapeData_) :: shapes, facets
TYPE(QuadraturePoint_) :: quad, facetQuad

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])
CALL obj%GetQuadraturePoints(quad)

! Test 1: order 2 in x and order 3 in y
BLOCK
  CALL obj%SetOrder(anisoOrder=[2_I4B, 3_I4B])
  CALL OK(obj%opt%GetTotalDOF() .EQ. 12_I4B, "anisoOrder: DOF count")

  CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)
  CALL OK(shapes%nns .EQ. 12_I4B, "anisoOrder: number of functions")
  CALL OK(IsPartitionOfUnity(shapes), "anisoOrder: partition of unity")

  CALL obj%GetFacetQuadraturePoints( &
    quad=quad, facetQuad=facetQuad, localFaceNumber=1_I4B)
  CALL obj%GetLocalFacetElemShapeData( &
    elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
    localFaceNumber=1_I4B)
  CALL OK(facets%nns .EQ. 3_I4B, "anisoOrder: quadratic facet 1")

  CALL obj%GetFacetQuadraturePoints( &
    quad=quad, facetQuad=facetQuad, localFaceNumber=2_I4B)
  CALL obj%GetLocalFacetElemShapeData( &
    elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
    localFaceNumber=2_I4B)
  CALL OK(facets%nns .EQ. 4_I4B, "anisoOrder: cubic facet 2")
END BLOCK

! Test 2: back to the same order in both directions
BLOCK
  CALL obj%SetOrder(order=2_I4B)
  CALL OK(obj%opt%GetTotalDOF() .EQ. 9_I4B, "order: DOF count")

  CALL obj%GetQuadraturePoints(quad)
  CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)
  CALL OK(shapes%nns .EQ. 9_I4B, "order: number of functions")
  CALL OK(IsPartitionOfUnity(shapes), "order: partition of unity")
END BLOCK

! Test 3: cellOrder alone
BLOCK
  CALL obj%SetOrder(cellOrder=[3_I4B, 1_I4B], tCell=2_I4B)
  CALL OK(obj%opt%GetTotalDOF() .EQ. 8_I4B, "cellOrder: DOF count")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! True if the functions sum to one at every quadrature point
FUNCTION IsPartitionOfUnity(elemsd) RESULT(ans)
  TYPE(ElemShapeData_), INTENT(IN) :: elemsd
  LOGICAL :: ans
  ans = ALL(ABS(SUM(elemsd%N(1:elemsd%nns, 1:elemsd%nips), DIM=1) &
                - 1.0_DFP) .LT. tol)
END FUNCTION IsPartitionOfUnity

END PROGRAM main
