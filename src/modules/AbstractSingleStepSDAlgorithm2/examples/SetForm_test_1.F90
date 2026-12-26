!> author: Shion Shimizu
! date: 2026-12-26
! summary: SetForm, GetForm, IsInitiated and DEALLOCATE of
!   AbstractSingleStepSDAlgorithm2_, through SingleSolveSDAlgorithm2_
!
!- Test 1: the form of a new object is "U".
!- Test 2: SetForm takes the first letter in any case, and marks the
!  object as not initiated.
!- Test 3: DEALLOCATE resets the form, the force evaluation and the
!  name, and marks the object as not initiated.
!- Test 4: in a debug build, an unknown form raises one error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SingleSolveSDAlgorithm2_Class, ONLY: SingleSolveSDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: one = 1
#else
INTEGER(I4B), PARAMETER :: one = 0
#endif

TYPE(SingleSolveSDAlgorithm2_) :: obj
INTEGER(I4B) :: nerr

! Test 1: default form
CALL OK(obj%GetForm() .EQ. "U", "new object: form U")
CALL OK(.NOT. obj%IsInitiated(), "new object: not initiated")

! Test 2: SetForm
CALL obj%NewmarkBetaMethod()
CALL obj%Initiate(0.1_DFP)
CALL OK(obj%IsInitiated(), "initiated")
CALL obj%SetForm("acceleration")
CALL OK(obj%GetForm() .EQ. "A", "SetForm('acceleration'): form A")
CALL OK(.NOT. obj%IsInitiated(), "SetForm: not initiated")
CALL obj%SetForm("u")
CALL OK(obj%GetForm() .EQ. "U", "SetForm('u'): form U")

! Test 3: DEALLOCATE
CALL obj%SetForm("A")
CALL obj%SetForceEvaluation("evaluate")
CALL obj%Initiate(0.1_DFP)
CALL obj%DEALLOCATE()
CALL OK(obj%GetForm() .EQ. "U", "DEALLOCATE: form U")
CALL OK(obj%GetForceEvaluation() .EQ. "I", "DEALLOCATE: force I")
CALL OK(LEN_TRIM(obj%name) .EQ. 0, "DEALLOCATE: no method")
CALL OK(.NOT. obj%IsInitiated(), "DEALLOCATE: not initiated")

! Test 4: unknown form
CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%SetForm("X")
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. one, "SetForm('X'): one error in debug")
CALL e%SetStopOnError(math%yes)

END PROGRAM main
