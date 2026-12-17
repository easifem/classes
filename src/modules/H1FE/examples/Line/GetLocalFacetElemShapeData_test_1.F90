!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: GetLocalFacetElemShapeData of LineH1LagrangeFE_
!
! A facet of a line is one of its end points. At end point i only the
! Lagrange function i is not zero.
! Test 1: the cell data has three functions at one point.
! Test 2: the cell functions are 1 and 0 at the end point.
! Test 3: the derivatives of the cell functions sum to zero.
! Test 4: the facet has one function with value 1 and weight 1.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LineH1LagrangeFE_Class, ONLY: LineH1LagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(LineH1LagrangeFE_) :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd
TYPE(QuadraturePoint_) :: quad, facetQuad
REAL(DFP) :: expected(3)
INTEGER(I4B) :: iface

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=2_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[4_I4B])

DO iface = 1, 2
  CALL obj%GetFacetQuadraturePoints(quad=quad, facetQuad=facetQuad, &
                                    localFaceNumber=iface)
  CALL obj%GetLocalFacetElemShapeData( &
    elemsd=elemsd, facetElemsd=facetElemsd, quad=quad, &
    facetQuad=facetQuad, localFaceNumber=iface)

  expected = 0.0_DFP
  expected(iface) = 1.0_DFP

  ! Test 1: sizes of the cell data
  CALL OK(elemsd%nns .EQ. 3_I4B, "three cell functions")
  CALL OK(elemsd%nips .EQ. 1_I4B, "one point in the cell")

  ! Test 2: values of the cell functions
  CALL OK(ALL(ABS(elemsd%N(1:3, 1) - expected) .LT. tol), &
          "cell functions at the end point")

  ! Test 3: derivatives of the cell functions
  CALL OK(ABS(SUM(elemsd%dNdXi(1:3, 1, 1))) .LT. tol, &
          "derivatives sum to zero")

  ! Test 4: facet data
  CALL OK(facetElemsd%nns .EQ. 1_I4B, "one facet function")
  CALL OK(facetElemsd%nips .EQ. 1_I4B, "one facet point")
  CALL OK(ABS(facetElemsd%N(1, 1) - 1.0_DFP) .LT. tol, "facet value")
  CALL OK(ABS(facetElemsd%ws(1) - 1.0_DFP) .LT. tol, "facet weight")
END DO

CALL obj%DEALLOCATE()
END PROGRAM main
