!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetTotalVertex returns the number of corner nodes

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

CALL e%SetQuietMode(math%yes)

! Test 1: a line has two vertices
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=3_I4B)
  CALL OK(obj%GetTotalVertex() .EQ. 2_I4B, "line vertices")
END BLOCK

! Test 2: a quadratic triangle still has three vertices
BLOCK
  CALL obj%Initiate(elemType=Triangle6, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=2_I4B)
  CALL OK(obj%GetTotalVertex() .EQ. 3_I4B, "triangle6 vertices")
END BLOCK

! Test 3: a quadrangle has four vertices
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL OK(obj%GetTotalVertex() .EQ. 4_I4B, "quadrangle vertices")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
