!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetNSD returns the spatial dimension given to Initiate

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

! Test 1: an uninitiated object has nsd zero
BLOCK
  CALL OK(obj%GetNSD() .EQ. 0_I4B, "default nsd")
END BLOCK

! Test 2: a line element embedded in 2D keeps nsd = 2
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Line, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL OK(obj%GetNSD() .EQ. 2_I4B, "line in 2D")
END BLOCK

! Test 3: a triangle in 3D space
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL OK(obj%GetNSD() .EQ. 3_I4B, "triangle in 3D")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
