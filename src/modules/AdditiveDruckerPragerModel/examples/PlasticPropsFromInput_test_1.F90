!> author: Shion Shimizu
! date: 2026-11-27
! summary: Plastic parameters from their inputs
!
! A missing dilatancy angle takes the friction angle; with `none`, a
! missing `etaBar` takes `eta`. A missing hardening modulus is zero.

PROGRAM main
USE AdditiveDruckerPragerModel_Class, ONLY: AdditiveDruckerPragerModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: etaBar not given
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  REAL(DFP) :: props(5)
  LOGICAL(LGT) :: isok

  CALL obj%PlasticPropsFromInput(vals=[5.0_DFP, 9.0_DFP, 0.5_DFP, 0.3_DFP, &
                                 1.2_DFP], &
                                 isGiven=[.TRUE., .FALSE., .TRUE., .FALSE., &
                                 .TRUE.], props=props, isok=isok)
  CALL OK(isok .AND. ALL(props .EQ. [5.0_DFP, math%zero, 0.5_DFP, &
          0.5_DFP, 1.2_DFP]), &
          "PlasticPropsFromInput: associative by default")
END BLOCK

! Test 2: etaBar given
BLOCK
  TYPE(AdditiveDruckerPragerModel_) :: obj
  REAL(DFP) :: props(5)
  LOGICAL(LGT) :: isok

  CALL obj%PlasticPropsFromInput(vals=[5.0_DFP, 9.0_DFP, 0.5_DFP, 0.3_DFP, &
                                 1.2_DFP], &
                                 isGiven=[.TRUE., .TRUE., .TRUE., .TRUE., &
                                 .TRUE.], props=props, isok=isok)
  CALL OK(isok .AND. ALL(props .EQ. [5.0_DFP, 9.0_DFP, 0.5_DFP, 0.3_DFP, &
          1.2_DFP]), &
          "PlasticPropsFromInput: given values")
END BLOCK
END PROGRAM main
