!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetTotalFace returns the number of facets of the element

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a line has two facets (its end points)
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=1_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL OK(obj%GetTotalFace() .EQ. 2_I4B, "line facets")
END BLOCK

! Test 2: a triangle has three facets
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL OK(obj%GetTotalFace() .EQ. 3_I4B, "triangle facets")
END BLOCK

! Test 3: a quadrangle has four facets
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL OK(obj%GetTotalFace() .EQ. 4_I4B, "quadrangle facets")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
