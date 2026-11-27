!> author: Shion Shimizu
! date: 2026-11-26
! summary: Convert the values of the inputs at a point to props
!
! The values are cut by the sizes of the inputs: five elastic inputs of
! one value, then the plastic inputs `yieldStress` and `vector` of three
! values.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: VectorPlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: E and nu, the yield stress and the vector
BLOCK
  TYPE(VectorPlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP) :: vals(9), props(6)
  LOGICAL(LGT) :: isGiven(7), isok

  CALL obj%SetElasticModel(linear)
  vals = [150.0_DFP, 0.25_DFP, math%zero, math%zero, math%zero, &
          math%two, 7.0_DFP, 8.0_DFP, 9.0_DFP]
  isGiven = [.TRUE., .TRUE., .FALSE., .FALSE., .FALSE., .TRUE., .TRUE.]
  CALL obj%PropsFromInput(vals=vals, isGiven=isGiven, props=props, &
                          isok=isok)

  CALL OK(isok, "PropsFromInput: accepted")
  CALL OK(ABS(props(1) - 100.0_DFP) .LT. tol * 100.0_DFP .AND. &
          ABS(props(2) - 60.0_DFP) .LT. tol * 60.0_DFP, &
          "PropsFromInput: elastic block")
  CALL OK(props(3) .EQ. math%two .AND. &
          ALL(props(4:6) .EQ. [7.0_DFP, 8.0_DFP, 9.0_DFP]), &
          "PropsFromInput: plastic block with the vector")
END BLOCK
END PROGRAM main
