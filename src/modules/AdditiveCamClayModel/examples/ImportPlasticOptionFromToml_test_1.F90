!> author: Shion Shimizu
! date: 2026-11-27
! summary: Import the yield function, the elastic law and the initial state
!
! The table mcc uses the default elastic law (`constantPoisson`) and OCR; the
! table `occHyper` the hyperelastic law, `frictionAngle` and the initial
! preconsolidation pressure.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: modified Cam clay, constantPoisson
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  LOGICAL(LGT) :: isok

  CALL obj%ImportFromToml(tomlName="mcc", filename="./toml/model.toml")
  CALL obj%ValidateModel(isok=isok)
  CALL OK(isok .AND. obj%IsPlasticInputRequired(5) .AND. &
          .NOT. obj%IsPlasticInputRequired(6), &
          "ImportPlasticOptionFromToml: MCC, constantPoisson")
  CALL OK(obj%GetInputPropName(9) .EQ. "OCR", &
          "ImportPlasticOptionFromToml: OCR named")
END BLOCK

! Test 2: original Cam clay, hyperelastic, p_c0 given
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP) :: vals(12), props(11)
  LOGICAL(LGT) :: isGiven(12), isok

  CALL obj%ImportFromToml(tomlName="occHyper", filename="./toml/model.toml")
  CALL OK(obj%IsPlasticInputRequired(6) .AND. &
          .NOT. obj%IsPlasticInputRequired(5), &
          "ImportPlasticOptionFromToml: hyperelastic")
  ! with p_c0 as an input, OCR is one and p_c0 is kept
  vals = math%zero
  vals(9) = 4.0_DFP
  vals(10) = 150.0_DFP
  vals(12) = 30.0_DFP
  isGiven = .FALSE.
  isGiven([9, 10, 12]) = .TRUE.
  CALL obj%PlasticPropsFromInput(vals=vals, isGiven=isGiven, props=props, &
                                 isok=isok)
  CALL OK(isok .AND. props(9) .EQ. math%one .AND. props(10) .EQ. 150.0_DFP, &
          "ImportPlasticOptionFromToml: initial p_c0 instead of OCR")
END BLOCK
END PROGRAM main
