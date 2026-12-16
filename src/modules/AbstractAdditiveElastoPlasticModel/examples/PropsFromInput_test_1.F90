!> author: Shion Shimizu
! date: 2026-11-25
! summary: Convert the values of the inputs at a point to props
!
! E = 150, nu = 0.25 and sy = 2 give [100, 60, 2].

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE PlasticTestModel_Class, ONLY: PlasticTestModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: E, nu and sy
BLOCK
  TYPE(PlasticTestModel_) :: obj
  TYPE(LinearElasticModel_) :: linear
  REAL(DFP) :: vals(6), props(3)
  LOGICAL(LGT) :: isGiven(6), isok
  CHARACTER(:), ALLOCATABLE :: msg

  CALL linear%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                                  shearModulus=60.0_DFP)
  CALL obj%SetElasticModel(linear)

  vals = [150.0_DFP, 0.25_DFP, math%zero, math%zero, math%zero, math%two]
  isGiven = [.TRUE., .TRUE., .FALSE., .FALSE., .FALSE., .TRUE.]
  CALL obj%PropsFromInput(vals=vals, isGiven=isGiven, props=props, &
                          isok=isok, msg=msg)
  CALL OK(isok .AND. LEN(msg) .EQ. 0, "PropsFromInput: accepted")
  CALL OK(ABS(props(1) - 100.0_DFP) .LT. tol .AND. &
          ABS(props(2) - 60.0_DFP) .LT. tol .AND. &
          ABS(props(3) - math%two) .LT. tol, "PropsFromInput: values")

  isGiven(2) = .FALSE.
  CALL obj%PropsFromInput(vals=vals, isGiven=isGiven, props=props, &
                          isok=isok, msg=msg)
  CALL OK(.NOT. isok .AND. LEN(msg) .GT. 0, &
          "PropsFromInput: one elastic constant is refused")
END BLOCK
END PROGRAM main
