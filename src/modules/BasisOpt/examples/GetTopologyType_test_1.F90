!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetTopologyType maps an element type to its topology

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE GlobalData, ONLY: Triangle6
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: elemType

CALL e%SetQuietMode(math%yes)

! Test 1: a linear triangle has triangle topology
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL OK(obj%GetTopologyType() .EQ. TypeElemNameOpt%Triangle, &
          "triangle topology")
END BLOCK

! Test 2: a six-node triangle also has triangle topology
! The element type itself is kept separately
BLOCK
  CALL obj%Initiate(elemType=Triangle6, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=2_I4B)
  CALL obj%GetParam(elemType=elemType)
  CALL OK(obj%GetTopologyType() .EQ. TypeElemNameOpt%Triangle, &
          "triangle6 topology")
  CALL OK(elemType .EQ. Triangle6, "triangle6 elemType")
END BLOCK

! Test 3: a quadrangle has quadrangle topology
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL OK(obj%GetTopologyType() .EQ. TypeElemNameOpt%Quadrangle, &
          "quadrangle topology")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
