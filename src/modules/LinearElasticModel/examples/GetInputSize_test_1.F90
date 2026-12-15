!> author: Shion Shimizu
! date: 2026-11-26
! summary: Number of values of an input
!
! Isotropic 1 each, orthotropic 3 each, transversely isotropic 2, 2 and
! 1, anisotropic 36.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL OK(obj%GetInputSize(1) .EQ. 1 .AND. obj%GetInputSize(5) .EQ. 1 &
          .AND. obj%GetTotalInputValues() .EQ. 5, &
          "GetInputSize: isotropic")
  CALL OK(obj%GetInputSize(6) .EQ. 0 .AND. obj%GetInputSize(0) .EQ. 0, &
          "GetInputSize: out of range")
END BLOCK

! Test 2: orthotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL OK(obj%GetInputSize(1) .EQ. 3 .AND. obj%GetInputSize(3) .EQ. 3 &
          .AND. obj%GetTotalInputValues() .EQ. 9, &
          "GetInputSize: orthotropic")
END BLOCK

! Test 3: transversely isotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=3)
  CALL OK(obj%GetInputSize(1) .EQ. 2 .AND. obj%GetInputSize(2) .EQ. 2 &
          .AND. obj%GetInputSize(3) .EQ. 1 .AND. &
          obj%GetTotalInputValues() .EQ. 5, &
          "GetInputSize: transversely isotropic")
END BLOCK

! Test 4: anisotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj

  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  CALL OK(obj%GetInputSize(1) .EQ. 36 .AND. obj%GetInputSize(2) .EQ. 0, &
          "GetInputSize: anisotropic")
END BLOCK
END PROGRAM main
