!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing ToNumber of ElasticityOpt with short and unknown names
!
! ToNumber compares the whole name. An unknown name gives 0. In debug
! builds it also raises an error, so the test switches off the stop on
! error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the long name of the transversely isotropic model
BLOCK
  CALL OK(TypeElasticityOpt%ToNumber("TransverselyIsotropic") .EQ. &
          TypeElasticityOpt%transIsotropic, &
          "ToNumber: TransverselyIsotropic")
END BLOCK

! Test 2: trailing blanks are ignored
BLOCK
  CALL OK(TypeElasticityOpt%ToNumber("iso   ") .EQ. &
          TypeElasticityOpt%isotropic, "ToNumber: trailing blanks")
END BLOCK

CALL e%SetStopOnError(math%no)

! Test 3: names with fewer than two characters
BLOCK
  CALL OK(TypeElasticityOpt%ToNumber("") .EQ. math%zero_i, &
          "ToNumber: empty name")
  CALL OK(TypeElasticityOpt%ToNumber("I") .EQ. math%zero_i, &
          "ToNumber: one letter")
END BLOCK

! Test 4: unknown words that start like a known name
BLOCK
  CALL OK(TypeElasticityOpt%ToNumber("ANYTHING") .EQ. math%zero_i, &
          "ToNumber: ANYTHING")
  CALL OK(TypeElasticityOpt%ToNumber("TRICLINIC") .EQ. math%zero_i, &
          "ToNumber: TRICLINIC")
  CALL OK(TypeElasticityOpt%ToNumber("ISOTROPICS") .EQ. math%zero_i, &
          "ToNumber: ISOTROPICS")
END BLOCK

CALL e%SetStopOnError(math%yes)

END PROGRAM main
