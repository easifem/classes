!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Testing ToString of ElasticityOpt with the keyword code

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the argument is passed by its keyword
BLOCK
  CHARACTER(:), ALLOCATABLE :: astr

  astr = TypeElasticityOpt%ToString(code=TypeElasticityOpt%isotropic)
  CALL OK(astr .EQ. TypeElasticityOpt%isotropic_char, &
          "ToString: code=isotropic")

  astr = TypeElasticityOpt%ToString(code=TypeElasticityOpt%orthotropic)
  CALL OK(astr .EQ. TypeElasticityOpt%orthotropic_char, &
          "ToString: code=orthotropic")
END BLOCK

END PROGRAM main
