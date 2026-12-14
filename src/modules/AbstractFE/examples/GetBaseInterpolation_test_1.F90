!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the four-character basis interpolation code
!
! Initiate stores the first four characters of baseInterpolation in upper
! case. For "Lagrange" GetBaseInterpolation returns "LAGR".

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

! Test 1: "Lagrange" is stored as "LAGR"
BLOCK
  CALL OK(obj%GetBaseInterpolation() .EQ. "LAGR", &
          "interpolation code is LAGR")
END BLOCK

! Test 2: GetParam returns the same code
BLOCK
  CHARACTER(4) :: interpol
  CALL obj%GetParam(baseInterpolation=interpol)
  CALL OK(interpol .EQ. obj%GetBaseInterpolation(), &
          "GetParam: same code")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
