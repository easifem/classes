!> author: Shion Shimizu
! date: 2026-11-23
! summary: Check the parameters of a point
!
! The default needs a positive bulk and shear modulus.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: positive moduli are valid
BLOCK
  TYPE(ElasticTestModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ValidateProps(props=[100.0_DFP, 60.0_DFP], isok=isok, msg=msg)
  CALL OK(isok .AND. LEN(msg) .EQ. 0, "ValidateProps: positive moduli")
END BLOCK

! Test 2: a negative bulk modulus is not valid
BLOCK
  TYPE(ElasticTestModel_) :: obj
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL obj%ValidateProps(props=[math%minus_one, 60.0_DFP], isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. LEN(msg) .GT. 0, &
          "ValidateProps: negative bulk modulus")
END BLOCK

! Test 3: a zero shear modulus is not valid
BLOCK
  TYPE(ElasticTestModel_) :: obj
  LOGICAL(LGT) :: isok

  CALL obj%ValidateProps(props=[100.0_DFP, math%zero], isok=isok)
  CALL OK(.NOT. isok, "ValidateProps: zero shear modulus")
END BLOCK
END PROGRAM main
