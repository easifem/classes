!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Display a parsed module file on a constant unit number
!
! The test writes a small module with one user type and one interface to
! a text file, and parses it with ReadModuleFile. Then it writes the
! object to a second text file with Display, and reads that file back.
! The unit number is a named constant.
!
! The tests check that:
!
! - the association status of each entry is printed once,
! - each entry is printed with its own label.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "Display_test_2_module.txt"
CHARACTER(*), PARAMETER :: outFile = "Display_test_2.txt"
INTEGER(I4B), PARAMETER :: unitNo = 57
CHARACTER(40), PARAMETER :: sample(25) = [CHARACTER(40) :: &
  & "!> author: Me", &
  & "! summary: A sample module", &
  & "", &
  & "MODULE Foo_Class", &
  & "USE GlobalData, ONLY: I4B", &
  & "IMPLICIT NONE", &
  & "", &
  & "!> author: Me", &
  & "! summary: A sample type", &
  & "", &
  & "TYPE :: Foo_", &
  & "  INTEGER(I4B) :: n = 0", &
  & "  !! number of items", &
  & "END TYPE Foo_", &
  & "", &
  & "!> author: Me", &
  & "! summary: Run foo", &
  & "", &
  & "INTERFACE", &
  & "  MODULE SUBROUTINE obj_Run(obj)", &
  & "    CLASS(Foo_), INTENT(INOUT) :: obj", &
  & "    !! foo object", &
  & "  END SUBROUTINE obj_Run", &
  & "END INTERFACE", &
  & "END MODULE Foo_Class"]

TYPE(FortranModuleFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
CALL obj%ReadModuleFile()

OPEN (unit=unitNo, file=outFile, status="replace", action="write")
CALL obj%Display(msg="my module", unitNo=unitNo)
CLOSE (unitNo)

! Test 1: user types
BLOCK
  CALL OK(CountLines(outFile, "userTypes(1)%ptr ASSOCIATED") .EQ. 1, &
          "status of the user type is printed once")
  CALL OK(CountLines(outFile, "userTypes(1)%ptr:") .EQ. 1, &
          "user type has its own label")
END BLOCK

! Test 2: procedures
BLOCK
  CALL OK(CountLines(outFile, "procs(1)%ptr ASSOCIATED") .EQ. 1, &
          "status of the procedure is printed once")
  CALL OK(CountLines(outFile, "procs(1)%ptr:") .EQ. 1, &
          "procedure has its own label")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

! Remove the output file
OPEN (unit=unitNo, file=outFile, status="old", action="readwrite")
CLOSE (unitNo, status="delete")

CONTAINS

!----------------------------------------------------------------------------
!                                                                WriteSample
!----------------------------------------------------------------------------

! Write the sample module to a text file
SUBROUTINE WriteSample(filename)
  CHARACTER(*), INTENT(IN) :: filename
  INTEGER(I4B) :: iunit, ii

  OPEN (newunit=iunit, file=filename, status="replace", action="write")
  DO ii = 1, SIZE(sample)
    WRITE (iunit, "(A)") TRIM(sample(ii))
  END DO
  CLOSE (iunit)
END SUBROUTINE WriteSample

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
