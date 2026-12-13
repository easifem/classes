!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a linear elastic model
!
! Display writes the model to a unit. The test writes to a file and
! reads it back.
!
! The tests check that:
!
! - an isotropic model prints its message, its status, its type and
!   the isotropic parameters,
! - a model that is not initiated prints only its message and status.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearElasticModel_Class, ONLY: TypeElasticityOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "Display_test_1.txt"
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

! Test 1: isotropic model
BLOCK
  TYPE(LinearElasticModel_) :: obj
  CALL obj%Initiate(elasticityType=TypeElasticityOpt%isotropic, &
                    youngsModulus=2.5_DFP, poissonRatio=0.25_DFP)
  OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
  CALL obj%Display(msg="my model", unitNo=unitNo)
  CLOSE (unitNo)
  CALL OK(CountLines(outFile, "my model") .GE. 1, "iso: message")
  CALL OK(CountLines(outFile, "isInitiated") .GE. 1, "iso: status")
  CALL OK(CountLines(outFile, "IsoLinearElasticModel") .GE. 1, &
          "iso: type")
  CALL OK(CountLines(outFile, "Young's modulus") .GE. 1, &
          "iso: Young's modulus")
END BLOCK

! Test 2: model not initiated
BLOCK
  TYPE(LinearElasticModel_) :: obj
  OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
  CALL obj%Display(msg="empty model", unitNo=unitNo)
  CLOSE (unitNo)
  CALL OK(CountLines(outFile, "empty model") .GE. 1, &
          "not initiated: message")
  CALL OK(CountLines(outFile, "isInitiated") .GE. 1, &
          "not initiated: status")
  CALL OK(CountLines(outFile, "elasticityType") .EQ. 0, &
          "not initiated: no type")
END BLOCK

! Remove the output file
OPEN (newunit=unitNo, file=outFile, status="old", action="readwrite")
CLOSE (unitNo, status="delete")

CONTAINS

!----------------------------------------------------------------------------
!                                                                 CountLines
!----------------------------------------------------------------------------

! Number of lines of the file that contain substr
FUNCTION CountLines(filename, substr) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filename, substr
  INTEGER(I4B) :: ans

  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: iunit, iostat

  ans = 0
  OPEN (newunit=iunit, file=filename, status="old", action="read")
  readLines: DO
    READ (iunit, "(A)", iostat=iostat, iomsg=iomsg) line
    IF (iostat .NE. 0) EXIT readLines
    IF (INDEX(line, substr) .GT. 0) ans = ans + 1
  END DO readLines
  CLOSE (iunit)
END FUNCTION CountLines

END PROGRAM main
