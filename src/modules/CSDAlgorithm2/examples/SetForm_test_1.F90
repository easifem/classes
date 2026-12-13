!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetForm and GetForm of CSDAlgorithm2_
!
! SetForm selects the u-form ("U") or the a-form ("A"), case
! insensitive, and marks the object as not initiated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CSDAlgorithm2_Class, ONLY: CSDAlgorithm2_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSDAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%BatheMethod()

! Test 1: the default form is U
BLOCK
  CALL OK(obj%GetForm() .EQ. "U", "default form is U")
END BLOCK

! Test 2: a lower case value is accepted and stored in upper case
BLOCK
  CALL obj%SetForm("a")
  CALL OK(obj%GetForm() .EQ. "A", "SetForm('a') gives A")
  CALL obj%SetForm("u")
  CALL OK(obj%GetForm() .EQ. "U", "SetForm('u') gives U")
END BLOCK

! Test 3: SetForm marks an initiated object as not initiated
BLOCK
  CALL obj%Initiate(dt=0.1_DFP)
  CALL obj%SetForm("A")
  CALL OK(.NOT. obj%IsInitiated(), "not initiated after SetForm")
END BLOCK

! Test 4: the form argument of a method routine calls SetForm, and a
! method routine without it resets the form to U
BLOCK
  CALL obj%NewmarkBetaMethod(form="A")
  CALL OK(obj%GetForm() .EQ. "A", "NewmarkBetaMethod(form='A')")
  CALL obj%BatheMethod()
  CALL OK(obj%GetForm() .EQ. "U", "BatheMethod() resets the form")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
