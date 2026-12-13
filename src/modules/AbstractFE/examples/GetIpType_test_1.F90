!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the interpolation point type code
!
! GetIpType returns the ipType given to Initiate. SetParam changes it.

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

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

! Test 1: value given to Initiate
BLOCK
  CALL OK(obj%GetIpType() .EQ. TypeInterpolationOpt%Equidistance, &
          "Initiate: Equidistance")
END BLOCK

! Test 2: value changed by SetParam
BLOCK
  CALL obj%SetParam(ipType=TypeInterpolationOpt%GaussLegendreLobatto)
  CALL OK(obj%GetIpType() .EQ. TypeInterpolationOpt%GaussLegendreLobatto, &
          "SetParam: GaussLegendreLobatto")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
