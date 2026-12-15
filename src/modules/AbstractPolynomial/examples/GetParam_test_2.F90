!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing GetParam of AbstractPolynomialSpace2D_
!
! AbstractPolynomialSpace2D_ is abstract, so the program defines an
! empty child type Space2D_.

PROGRAM main
USE AbstractPolynomialSpace2D_Class, ONLY: AbstractPolynomialSpace2D_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE, EXTENDS(AbstractPolynomialSpace2D_) :: Space2D_
END TYPE Space2D_

TYPE(Space2D_) :: obj
INTEGER(I4B) :: n

CALL e%SetQuietMode(math%yes)

! Test 1: the default order is zero
BLOCK
  n = -1_I4B
  CALL obj%GetParam(n=n)
  CALL OK(n .EQ. 0_I4B, "default order is 0")
END BLOCK

! Test 2: GetParam returns the order set by SetParam
BLOCK
  CALL obj%SetParam(n=5_I4B)
  CALL obj%GetParam(n=n)
  CALL OK(n .EQ. 5_I4B, "GetParam gives order 5")
END BLOCK

! Test 3: GetParam without n does not change the order
BLOCK
  CALL obj%GetParam()
  n = -1_I4B
  CALL obj%GetParam(n=n)
  CALL OK(n .EQ. 5_I4B, "GetParam() keeps order 5")
END BLOCK

! Test 4: Deallocate resets the order
BLOCK
  CALL obj%DEALLOCATE()
  CALL obj%GetParam(n=n)
  CALL OK(n .EQ. 0_I4B, "order is 0 after Deallocate")
END BLOCK

END PROGRAM main
