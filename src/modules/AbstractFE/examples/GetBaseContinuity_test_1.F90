!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Read the two-character basis continuity code
!
! Initiate stores the first two characters of baseContinuity in upper
! case. GetBaseContinuity returns this code. GetParam returns the same
! value.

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

! Lower case input is stored in upper case.
CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="h1", baseInterpolation="Lagrange", &
                  order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., &
                  quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

! Test 1: the code is "H1"
BLOCK
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", "continuity code is H1")
END BLOCK

! Test 2: GetParam returns the same code
BLOCK
  CHARACTER(2) :: cont
  CALL obj%GetParam(baseContinuity=cont)
  CALL OK(cont .EQ. obj%GetBaseContinuity(), "GetParam: same code")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
