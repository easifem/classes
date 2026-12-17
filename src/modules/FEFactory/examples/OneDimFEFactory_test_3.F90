!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: OneDimFEFactory skips leading blanks and rejects short names
!
! A debug build raises an error for a name that OneDimFEFactory does not
! accept. SetStopOnError(.FALSE.) lets the program go on, so the test can
! count the errors.
!
! The check of the error needs a debug build of easifemClasses.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEFactoryUtility, ONLY: OneDimFEFactory
USE GlobalData, ONLY: I4B
USE OneDimOrthogonalFE_Class, ONLY: OneDimOrthogonalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: leading blanks are skipped
BLOCK
  CLASS(AbstractOneDimFE_), POINTER :: fe
  INTEGER(I4B) :: nerr
  LOGICAL :: isok
  nerr = e%GetCounter(EXCEPTION_ERROR)
  fe => OneDimFEFactory(baseInterpolation="  orthogonal")
  isok = e%GetCounter(EXCEPTION_ERROR) .EQ. nerr
  CALL OK(isok, "leading blanks: no error")
  IF (isok) THEN
    isok = .FALSE.
    SELECT TYPE (fe)
    TYPE IS (OneDimOrthogonalFE_)
      isok = .TRUE.
    END SELECT
    CALL OK(isok, "leading blanks: orthogonal")
    DEALLOCATE (fe)
  END IF
END BLOCK

! Test 2: a short baseInterpolation
BLOCK
  CLASS(AbstractOneDimFE_), POINTER :: fe
  INTEGER(I4B) :: nerr
  nerr = e%GetCounter(EXCEPTION_ERROR)
  fe => OneDimFEFactory(baseInterpolation="Lag")
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "baseInterpolation=Lag: one error")
END BLOCK

CALL e%SetStopOnError(math%yes)

END PROGRAM main
