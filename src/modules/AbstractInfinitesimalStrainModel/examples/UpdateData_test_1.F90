!> author: Shion Shimizu
! date: 2026-11-23
! summary: Get the parameter data with UpdateData
!
! UpdateData is the same as GetData.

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

! Test 1: UpdateData gives the default parameters
BLOCK
  TYPE(ElasticTestModel_) :: obj
  REAL(DFP) :: buf(5)
  INTEGER(I4B) :: tsize

  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)
  CALL obj%UpdateData(DATA=buf, tsize=tsize)

  CALL OK(tsize .EQ. 2, "UpdateData: tsize")
  CALL OK(ABS(buf(1) - 100.0_DFP) .LT. tol .AND. &
          ABS(buf(2) - 60.0_DFP) .LT. tol, "UpdateData: values")
END BLOCK
END PROGRAM main
