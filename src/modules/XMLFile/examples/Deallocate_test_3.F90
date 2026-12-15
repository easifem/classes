!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Deallocate resets every setting of an XMLFile
!
! A reused object must not keep the settings of the previous file.
! The standalone flag has no Get method, so this test reads it from the
! output of Display.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

TYPE(XMLFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the standalone flag of the first file is reset
! The declaration of XMLFile_data_2.xml has standalone="yes"
CALL obj%IMPORT(filename="./XMLFile_data_2.xml")
CALL OK(IsStandalone(), "Deallocate: standalone is read from the file")
CALL obj%DEALLOCATE()
CALL obj%Initiate(filename="./XMLFile_data_1.xml", mode="READ")
CALL OK(.NOT. IsStandalone(), "Deallocate: standalone is reset")
CALL obj%DEALLOCATE()

! Test 2: flags set before Initiate are reset too
CALL obj%SetNewStat(math%yes)
CALL obj%SetOverwriteStat(math%yes)
CALL obj%DEALLOCATE()
CALL OK(.NOT. obj%IsNew(), "Deallocate (not initiated): not IsNew")
CALL OK(.NOT. obj%IsOverwrite(), &
        "Deallocate (not initiated): not IsOverwrite")

CONTAINS

! Reads the standalone flag from the output of Display
FUNCTION IsStandalone() RESULT(ans)
  LOGICAL(LGT) :: ans
    !! .TRUE. if Display prints TRUE for standalone
  CHARACTER(256) :: line, msg
  INTEGER(I4B) :: unitNo, ierr

  ans = .FALSE.
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL obj%Display(msg="obj", unitNo=unitNo)
  REWIND (unitNo)
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=ierr, IOMSG=msg) line
    IF (ierr .NE. 0) EXIT readLoop
    IF (INDEX(line, "standalone") .GT. 0) THEN
      ans = INDEX(line, "TRUE") .GT. 0
    END IF
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION IsStandalone

END PROGRAM main
