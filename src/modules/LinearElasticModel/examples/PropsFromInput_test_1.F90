!> author: Shion Shimizu
! date: 2026-11-25
! summary: Bulk and shear modulus from the inputs of a point
!
! E = 150 and nu = 0.25 give K = 100 and G = 60. One constant is not
! enough.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: E and nu
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: vals(5), props(2)
  LOGICAL(LGT) :: isGiven(5), isok
  CHARACTER(:), ALLOCATABLE :: msg

  vals = [150.0_DFP, 0.25_DFP, math%zero, math%zero, math%zero]
  isGiven = [.TRUE., .TRUE., .FALSE., .FALSE., .FALSE.]
  CALL obj%PropsFromInput(vals=vals, isGiven=isGiven, props=props, &
                          isok=isok, msg=msg)

  CALL OK(isok .AND. LEN(msg) .EQ. 0, "PropsFromInput: E and nu accepted")
  CALL OK(ABS(props(1) - 100.0_DFP) .LT. tol, "PropsFromInput: K")
  CALL OK(ABS(props(2) - 60.0_DFP) .LT. tol, "PropsFromInput: G")
END BLOCK

! Test 2: only one constant
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: vals(5), props(2)
  LOGICAL(LGT) :: isGiven(5), isok
  CHARACTER(:), ALLOCATABLE :: msg

  vals = [150.0_DFP, math%zero, math%zero, math%zero, math%zero]
  isGiven = [.TRUE., .FALSE., .FALSE., .FALSE., .FALSE.]
  CALL obj%PropsFromInput(vals=vals, isGiven=isGiven, props=props, &
                          isok=isok, msg=msg)

  CALL OK(.NOT. isok .AND. LEN(msg) .GT. 0, &
          "PropsFromInput: one constant is rejected")
END BLOCK
END PROGRAM main
