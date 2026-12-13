!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the reference topology of a triangle element
!
! GetTopologyType returns the topology code of the element. A linear
! and a quadratic triangle both have the triangle topology. A copy keeps
! the topology of its source.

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
TYPE(TriangleH1LagrangeFE_) :: other

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

! Test 1: linear triangle has the triangle topology
BLOCK
  CALL OK(obj%GetTopologyType() .EQ. TypeElemNameOpt%Triangle, &
          "linear triangle: topology")
END BLOCK

! Test 2: a higher order does not change the topology
BLOCK
  CALL obj%SetOrder(order=2_I4B)
  CALL OK(obj%GetTopologyType() .EQ. TypeElemNameOpt%Triangle, &
          "quadratic triangle: topology")
END BLOCK

! Test 3: a copy has the same topology
BLOCK
  CALL other%Copy(obj)
  CALL OK(other%GetTopologyType() .EQ. obj%GetTopologyType(), &
          "copy: same topology")
END BLOCK

CALL obj%DEALLOCATE()
CALL other%DEALLOCATE()
END PROGRAM main
