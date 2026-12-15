!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing GetParam of AbstractPolynomialSpace3D_
!
! AbstractPolynomialSpace3D_ is abstract, so the program defines an
! empty child type Space3D_.

PROGRAM main
USE AbstractPolynomialSpace3D_Class, ONLY: AbstractPolynomialSpace3D_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE, EXTENDS(AbstractPolynomialSpace3D_) :: Space3D_
END TYPE Space3D_

TYPE(Space3D_) :: obj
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
  CALL obj%SetParam(n=4_I4B)
  CALL obj%GetParam(n=n)
  CALL OK(n .EQ. 4_I4B, "GetParam gives order 4")
END BLOCK

! Test 3: GetParam without n does not change the order
BLOCK
  CALL obj%GetParam()
  n = -1_I4B
  CALL obj%GetParam(n=n)
  CALL OK(n .EQ. 4_I4B, "GetParam() keeps order 4")
END BLOCK

! Test 4: Deallocate resets the order
BLOCK
  CALL obj%DEALLOCATE()
  CALL obj%GetParam(n=n)
  CALL OK(n .EQ. 0_I4B, "order is 0 after Deallocate")
END BLOCK

END PROGRAM main
