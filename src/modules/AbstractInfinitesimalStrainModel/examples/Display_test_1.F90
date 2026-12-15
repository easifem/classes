!> author: Shion Shimizu
! date: 2026-11-23
! summary: Display a small strain model
!
! `Display` prints the name and every default parameter with its
! name. It also prints the number of internal variables and whether
! the tangent is symmetric. The test writes to a scratch file and
! reads it back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: Display prints the name and the names of the parameters
BLOCK
  TYPE(ElasticTestModel_) :: obj
  INTEGER(I4B) :: unitNo, ios
  CHARACTER(256) :: aline, iomsg
  LOGICAL(LGT) :: hasName, hasBulk

  CALL obj%SetName("elasticTest")
  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE", &
        FORM="FORMATTED")
  CALL obj%Display("model: ", unitNo=unitNo)
  REWIND (unitNo)

  hasName = .FALSE.
  hasBulk = .FALSE.
  read_loop: DO
    READ (unitNo, "(A)", IOSTAT=ios, IOMSG=iomsg) aline
    IF (ios .NE. 0) EXIT read_loop
    IF (INDEX(aline, "elasticTest") .GT. 0) hasName = .TRUE.
    IF (INDEX(aline, "bulkModulus") .GT. 0) hasBulk = .TRUE.
  END DO read_loop
  CLOSE (unitNo)

  CALL OK(hasName, "Display: name")
  CALL OK(hasBulk, "Display: names of the parameters")
END BLOCK
END PROGRAM main
