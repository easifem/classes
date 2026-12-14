!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the quadrature rule of a triangle element
!
! SetQuadratureType is implemented by the child class. The triangle uses
! the first entry of quadratureType, or else quadratureType1. The test
! sets the stored rule again through both arguments. The rule and the
! number of quadrature points stay the same.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE
TYPE(TriangleH1LagrangeFE_) :: obj
INTEGER(I4B) :: types0(3), types(3), nips0

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

types0 = 0
CALL obj%GetParam(quadratureType=types0)
nips0 = obj%GetTotalQuadraturePoints()

! Test 1: set the rule with the quadratureType array
BLOCK
  types = 0
  CALL obj%SetQuadratureType(quadratureType=types0(1:1))
  CALL obj%GetParam(quadratureType=types)
  CALL OK(types(1) .EQ. types0(1), "array argument: rule kept")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. nips0, &
          "array argument: point count kept")
END BLOCK

! Test 2: set the rule with quadratureType1
BLOCK
  types = 0
  CALL obj%SetQuadratureType(quadratureType1=types0(1))
  CALL obj%GetParam(quadratureType=types)
  CALL OK(types(1) .EQ. types0(1), "quadratureType1: rule kept")
  CALL OK(obj%GetTotalQuadraturePoints() .EQ. nips0, &
          "quadratureType1: point count kept")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
