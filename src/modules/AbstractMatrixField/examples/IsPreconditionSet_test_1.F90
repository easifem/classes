!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Check whether the preconditioner of a matrix field is set
!
! IsPreconditionSet returns the component isPmatInitiated. It is false
! for a new matrix field and after DEALLOCATE. A child class sets it
! when it builds or imports the preconditioner; here it is set by hand,
! because MatrixField has no public method to build one.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MatrixField_Class, ONLY: MatrixField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MatrixField_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new matrix field has no preconditioner
BLOCK
  CALL OK(.NOT. obj%IsPreconditionSet(), "new: IsPreconditionSet()")
END BLOCK

! Test 2: the result follows isPmatInitiated
BLOCK
  obj%isPmatInitiated = math%yes
  CALL OK(obj%IsPreconditionSet(), "set: IsPreconditionSet()")
END BLOCK

! Test 3: DEALLOCATE clears it
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsPreconditionSet(), &
          "DEALLOCATE: IsPreconditionSet()")
END BLOCK
END PROGRAM main
