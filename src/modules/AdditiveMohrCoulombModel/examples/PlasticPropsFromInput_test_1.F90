!> author: Shion Shimizu
! date: 2026-11-27
! summary: Plastic parameters from their inputs
!
! A missing dilatancy angle takes the friction angle, a missing
! hardening modulus is zero.

PROGRAM main
USE AdditiveMohrCoulombModel_Class, ONLY: AdditiveMohrCoulombModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: dilatancy angle not given
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj
  REAL(DFP) :: props(4)
  LOGICAL(LGT) :: isok

  CALL obj%PlasticPropsFromInput(vals=[5.0_DFP, 9.0_DFP, 30.0_DFP, &
                                       10.0_DFP], &
                                 isGiven=[.TRUE., .FALSE., .TRUE., .FALSE.], &
                                 props=props, isok=isok)
  CALL OK(isok .AND. ALL(props .EQ. [5.0_DFP, math%zero, 30.0_DFP, &
          30.0_DFP]), &
          "PlasticPropsFromInput: associative by default")
END BLOCK

! Test 2: all given
BLOCK
  TYPE(AdditiveMohrCoulombModel_) :: obj
  REAL(DFP) :: props(4)
  LOGICAL(LGT) :: isok

  CALL obj%PlasticPropsFromInput(vals=[5.0_DFP, 9.0_DFP, 30.0_DFP, &
                                       10.0_DFP], &
                                 isGiven=[.TRUE., .TRUE., .TRUE., .TRUE.], &
                                 props=props, isok=isok)
  CALL OK(isok .AND. ALL(props .EQ. [5.0_DFP, 9.0_DFP, 30.0_DFP, &
          10.0_DFP]), &
          "PlasticPropsFromInput: given values")
END BLOCK
END PROGRAM main
