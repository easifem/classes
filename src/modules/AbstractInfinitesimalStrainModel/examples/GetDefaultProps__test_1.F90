!> author: Shion Shimizu
! date: 2026-11-23
! summary: Default parameters without allocation
!
! `GetDefaultProps_` writes the default parameters to a given array
! and returns their number.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: nothing is written before the parameters are set
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP) :: ans(5)
  INTEGER(I4B) :: tsize

  CALL obj%GetDefaultProps_(ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 0, "GetDefaultProps_: tsize is zero")
END BLOCK

! Test 2: the values that are set
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP) :: ans(5)
  INTEGER(I4B) :: tsize

  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  CALL obj%GetDefaultProps_(ans=ans, tsize=tsize)

  CALL OK(tsize .EQ. 2, "GetDefaultProps_: tsize")
  CALL OK(ABS(ans(1) - 100.0_DFP) .LT. tol .AND. &
          ABS(ans(2) - 60.0_DFP) .LT. tol, "GetDefaultProps_: values")
END BLOCK
END PROGRAM main
