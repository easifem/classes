!> author: Shion Shimizu
! date: 2026-11-25
! summary: The model is plastic
!
! It has a plastic strain of size 6.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: plastic
BLOCK
  TYPE(PlasticTestModel_) :: obj

  CALL OK(obj%IsPlastic() .AND. obj%GetPlasticStrainSize() .EQ. 6, &
          "IsPlastic: plastic strain of size 6")
END BLOCK
END PROGRAM main
