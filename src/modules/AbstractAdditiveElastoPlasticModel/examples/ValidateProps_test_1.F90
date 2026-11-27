!> author: Shion Shimizu
! date: 2026-11-25
! summary: Check the parameters of a point
!
! The elastic block first, then the plastic parameters.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: OwnElasticTestModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: good, bad modulus, bad yield stress
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  CALL obj%ValidateProps(props=[100.0_DFP, 60.0_DFP, math%two], isok=isok, &
                         msg=msg)
  CALL OK(isok .AND. LEN(msg) .EQ. 0, "ValidateProps: accepted")
  CALL obj%ValidateProps(props=[100.0_DFP, math%minus_one, math%two], &
                         isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "modulus") .GT. 0, &
          "ValidateProps: modulus")
  CALL obj%ValidateProps(props=[100.0_DFP, 60.0_DFP, math%zero], isok=isok, &
                         msg=msg)
  CALL OK(.NOT. isok .AND. INDEX(msg, "yieldStress") .GT. 0, &
          "ValidateProps: yield stress")
END BLOCK

! Test 2: own elasticity, the reference moduli are checked
BLOCK
  TYPE(OwnElasticTestModel_) :: own
  LOGICAL(LGT) :: isok

  CALL own%ValidateProps(props=[100.0_DFP, math%zero], isok=isok)
  CALL OK(.NOT. isok, "ValidateProps: own elasticity")
END BLOCK
END PROGRAM main
