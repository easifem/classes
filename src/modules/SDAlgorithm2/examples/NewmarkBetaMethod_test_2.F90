!> author: Shion Shimizu
! date: 2026-12-17
! summary: The method routines of SDAlgorithm2_ keep the form and the
!   force evaluation option
!
! The test calls NewmarkBetaMethod, HHTAlphaMethod,
! GeneralizedAlphaMethod and CollocationMethod. The result must not
! depend on the order of these calls and of SetForm and
! SetForceEvaluation.
!
!- Without the argument form, the form of the object is kept.
!- With the argument form, the argument is used.
!- With the evaluate option, Initiate gives rhs_f1 = 0 and rhs_f2 = 1.
!- DEALLOCATE still resets both to the defaults, U and I.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP, dt = 0.1_DFP
CHARACTER(4), PARAMETER :: names(4) = ["NEWM", "HHTA", "GENA", "COLL"]
TYPE(SDAlgorithm2_) :: obj, ref
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)

DO ii = 1, SIZE(names)
  CALL CheckMethod(names(ii))
END DO

CONTAINS

! Calls the method routine of the given name
SUBROUTINE SetMethod(obj, name, form)
  TYPE(SDAlgorithm2_), INTENT(INOUT) :: obj
  CHARACTER(*), INTENT(IN) :: name
  CHARACTER(*), OPTIONAL, INTENT(IN) :: form

  SELECT CASE (name)
  CASE ("NEWM")
    CALL obj%NewmarkBetaMethod(form=form)
  CASE ("HHTA")
    CALL obj%HHTAlphaMethod(form=form)
  CASE ("GENA")
    CALL obj%GeneralizedAlphaMethod(form=form)
  CASE ("COLL")
    CALL obj%CollocationMethod(form=form)
  CASE DEFAULT
    CALL OK(math%no, name//": unknown method")
  END SELECT
END SUBROUTINE SetMethod

! Checks one method
SUBROUTINE CheckMethod(name)
  CHARACTER(*), INTENT(IN) :: name

  ! Test 1: the options are set before the method
  CALL obj%DEALLOCATE()
  CALL obj%SetForceEvaluation("evaluate")
  CALL obj%SetForm("A")
  CALL SetMethod(obj, name)
  CALL OK(obj%name .EQ. name, name//": name")
  CALL OK(obj%GetForm() .EQ. "A", name//": form is kept")
  CALL OK(obj%GetForceEvaluation() .EQ. "E", name//": option is kept")
  CALL OK(.NOT. obj%IsInitiated(), name//": not initiated")

  ! Test 2: the options are set after the method, same coefficients
  CALL ref%DEALLOCATE()
  CALL SetMethod(ref, name)
  CALL ref%SetForm("A")
  CALL ref%SetForceEvaluation("evaluate")
  CALL obj%Initiate(dt=dt)
  CALL ref%Initiate(dt=dt)
  CALL OK(ABS(obj%rhs_f1) .LT. tol .AND. &
          ABS(obj%rhs_f2 - 1.0_DFP) .LT. tol, name//": rhs_f")
  CALL OK(ALL(ABS(obj%tanmat - ref%tanmat) .LT. tol) .AND. &
          ALL(ABS(obj%dis - ref%dis) .LT. tol), &
          name//": the order of the calls does not matter")

  ! Test 3: the argument form is used, and the option is kept
  CALL SetMethod(obj, name, form="U")
  CALL OK(obj%GetForm() .EQ. "U", name//": argument form is used")
  CALL OK(obj%GetForceEvaluation() .EQ. "E", &
          name//": option is kept with form")

  ! Test 4: DEALLOCATE resets the form and the option
  CALL obj%SetForm("A")
  CALL obj%DEALLOCATE()
  CALL SetMethod(obj, name)
  CALL OK(obj%GetForm() .EQ. "U", name//": DEALLOCATE, form U")
  CALL OK(obj%GetForceEvaluation() .EQ. "I", &
          name//": DEALLOCATE, option I")
END SUBROUTINE CheckMethod

END PROGRAM main
