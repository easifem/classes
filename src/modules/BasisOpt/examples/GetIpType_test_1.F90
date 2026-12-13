!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetIpType returns the interpolation point type

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: without ipType the default is Equidistance
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=2_I4B)
  CALL OK(obj%GetIpType() .EQ. TypeInterpolationOpt%Equidistance, &
          "default ipType")
END BLOCK

! Test 2: an explicit ipType is stored
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=2_I4B, &
                    ipType=TypeInterpolationOpt%GaussLegendreLobatto)
  CALL OK(obj%GetIpType() .EQ. TypeInterpolationOpt%GaussLegendreLobatto, &
          "GaussLegendreLobatto ipType")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
