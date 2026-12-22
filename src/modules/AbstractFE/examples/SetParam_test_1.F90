!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Update stored basis options with SetParam
!
! Changes the order, the interpolation point type and the quadrature
! order of a linear triangle with SetParam, and reads them back with
! GetParam and GetIpType. Arguments that are not passed keep their
! values.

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
INTEGER(I4B) :: order, nsd, quadOrder(3)

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[2_I4B])

! Test 1: SetParam changes the order; nsd keeps its value
BLOCK
  CALL obj%SetParam(order=3_I4B)
  CALL obj%GetParam(order=order, nsd=nsd)
  CALL OK(order .EQ. 3_I4B, "SetParam: order")
  CALL OK(nsd .EQ. 2_I4B, "SetParam: nsd unchanged")
END BLOCK

! Test 2: SetParam changes the interpolation point type
BLOCK
  CALL obj%SetParam(ipType=TypeInterpolationOpt%GaussLegendreLobatto)
  CALL OK(obj%GetIpType() .EQ. TypeInterpolationOpt%GaussLegendreLobatto, &
          "SetParam: ipType")
END BLOCK

! Test 3: SetParam changes the quadrature order in direction 1. An order
! by direction needs a quadrature that is not homogeneous.
BLOCK
  CALL obj%SetParam(quadratureIsHomogeneous=.FALSE., &
                    quadratureOrder1=6_I4B)
  CALL obj%GetParam(quadratureOrder=quadOrder)
  CALL OK(quadOrder(1) .EQ. 6_I4B, "SetParam: quadratureOrder1")
END BLOCK

! Test 4: SetParam does not change the initialization flag
BLOCK
  CALL OK(obj%isInit, "SetParam: isInit unchanged")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
