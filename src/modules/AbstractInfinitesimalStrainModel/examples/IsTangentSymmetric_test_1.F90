!> author: Shion Shimizu
! date: 2026-11-23
! summary: Symmetry of the consistent tangent
!
! The default is true.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the default is true
BLOCK
  TYPE(ElasticTestModel_) :: obj

  CALL OK(obj%IsTangentSymmetric(props=[100.0_DFP, 60.0_DFP]), &
          "IsTangentSymmetric: true")
END BLOCK
END PROGRAM main
