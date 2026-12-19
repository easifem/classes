!> author: Shion Shimizu
! date: 2026-11-23
! summary: Display a small strain model
!
! `Display` prints the name and every default parameter with its
! name. It also prints the number of internal variables and whether
! the tangent is symmetric. The test writes to a text file and
! reads it back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticTestModel_Class, ONLY: ElasticTestModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_

IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: Display prints the name and the names of the parameters
BLOCK
  CHARACTER(*), PARAMETER :: fname = "./Display_test_1_out.txt"
  TYPE(ElasticTestModel_) :: obj
  TYPE(TxtFile_) :: afile
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: hasName, hasBulk

  CALL obj%SetName("elasticTest")
  CALL obj%SetBulkShearModulus(bulkModulus=100.0_DFP, &
                               shearModulus=60.0_DFP)

  CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL obj%Display("model: ", unitNo=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)

  hasName = .FALSE.
  hasBulk = .FALSE.
  DO ii = 1, SIZE(lines)
    IF (INDEX(lines(ii)%chars(), "elasticTest") .GT. 0) hasName = .TRUE.
    IF (INDEX(lines(ii)%chars(), "bulkModulus") .GT. 0) hasBulk = .TRUE.
  END DO

  CALL OK(hasName, "Display: name")
  CALL OK(hasBulk, "Display: names of the parameters")
END BLOCK
END PROGRAM main
