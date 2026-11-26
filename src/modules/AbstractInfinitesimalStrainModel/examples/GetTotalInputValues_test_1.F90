!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of values of all inputs
!
! The sum of the sizes of the inputs: the size of `vals` in
! `PropsFromInput`.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ElasticTestModel_Class, ONLY: VectorTestModel_
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: scalar inputs, with and without the extra parameter
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL OK(obj%GetTotalInputValues() .EQ. 2, "GetTotalInputValues: 2")
  obj%hasExtra = .TRUE.
  CALL OK(obj%GetTotalInputValues() .EQ. 3, "GetTotalInputValues: 3")
END BLOCK

! Test 2: two scalar inputs and one of three values
BLOCK
  TYPE(VectorTestModel_) :: obj

  CALL OK(obj%GetTotalInputs() .EQ. 3 .AND. &
          obj%GetTotalInputValues() .EQ. 5, "GetTotalInputValues: 5")
END BLOCK
END PROGRAM main
