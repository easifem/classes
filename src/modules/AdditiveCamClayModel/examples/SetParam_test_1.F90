!> author: Shion Shimizu
! date: 2026-11-27
! summary: Set the default parameters
!
! The yield function and the elastic law are names in any case. The
! optional parameters default to `poissonRatio` = 0.3, OCR = 1 and zero.

PROGRAM main
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: defaults
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL obj%SetParam(yieldType="modified", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP)
  props = obj%GetDefaultProps()
  CALL OK(SIZE(props) .EQ. 11, "SetParam: size of props")
  CALL OK(ALL(props(1:5) .EQ. [0.2_DFP, 0.04_DFP, 1.2_DFP, math%one, &
                               0.3_DFP]), "SetParam: first five")
  CALL OK(ALL(props(6:11) .EQ. [math%zero, math%zero, 100.0_DFP, &
                                math%one, math%zero, math%zero]), &
          "SetParam: defaults of the others")
END BLOCK

! Test 2: hyperelastic law and preconsolidation pressure, names in any case
BLOCK
  TYPE(AdditiveCamClayModel_) :: obj
  REAL(DFP), ALLOCATABLE :: props(:)

  CALL obj%SetParam(yieldType="ORIGINAL", compressionIndex=0.2_DFP, &
                    swellingIndex=0.04_DFP, M=1.2_DFP, voidRatio=math%one, &
                    referencePressure=100.0_DFP, elasticity="HyperElastic", &
                    shearModulus=3000.0_DFP, couplingCoefficient=20.0_DFP, &
                    preconsolidationPressure=150.0_DFP, &
                    minimumPressure=math%one)
  props = obj%GetDefaultProps()
  CALL OK(ALL(props(6:11) .EQ. [3000.0_DFP, 20.0_DFP, 100.0_DFP, &
                                math%one, 150.0_DFP, math%one]), &
          "SetParam: hyperelastic and p_c0")
  CALL OK(obj%IsPlasticInputRequired(6) .AND. &
          .NOT. obj%IsPlasticInputRequired(5), &
          "SetParam: hyperelastic needs shearModulus")
END BLOCK
END PROGRAM main
