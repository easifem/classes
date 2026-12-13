!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a CatalystAdaptor_ object
!
! Display always writes msg, isActive and isInit. If isActive is true,
! it also writes the options: frequency, implementation, searchPath,
! channelName, the scripts and the env variables. The output goes to a
! file, which the test reads back.
!
! The options are read from ImportFromToml_test_1.toml with
! isActive = false. Test 2 sets isActive to true by hand to show the
! options; catalyst is not initialized.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CatalystAdaptor_Class, ONLY: CatalystAdaptor_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFile = "./ImportFromToml_test_1.toml"
CHARACTER(*), PARAMETER :: outFile = "./Display_test_1.txt"
TYPE(CatalystAdaptor_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=tomlFile)
node => NULL()
CALL toml_get(table, "case1", node)
CALL obj%ImportFromToml(table=node)
node => NULL()

! Test 1: inactive catalyst, only msg, isActive and isInit
BLOCK
  INTEGER(I4B) :: unitNo

  OPEN (NEWUNIT=unitNo, FILE=outFile, STATUS="REPLACE", ACTION="WRITE")
  CALL obj%Display(msg="catalyst:", unitno=unitNo)
  CLOSE (unitNo)

  CALL OK(HasText(outFile, "catalyst:"), "Display (inactive): msg")
  CALL OK(HasText(outFile, "isActive"), "Display (inactive): isActive")
  CALL OK(HasText(outFile, "isInit"), "Display (inactive): isInit")
  CALL OK(.NOT. HasText(outFile, "frequency"), &
          "Display (inactive): no options")
END BLOCK

! Test 2: active catalyst, the options are written too
BLOCK
  INTEGER(I4B) :: unitNo

  obj%isActive = math%yes
  OPEN (NEWUNIT=unitNo, FILE=outFile, STATUS="REPLACE", ACTION="WRITE")
  CALL obj%Display(msg="catalyst:", unitno=unitNo)
  CLOSE (unitNo)

  CALL OK(HasText(outFile, "frequency"), "Display (active): frequency")
  CALL OK(HasText(outFile, "myimpl"), "Display (active): implementation")
  CALL OK(HasText(outFile, "/opt/catalyst"), "Display (active): searchPath")
  CALL OK(HasText(outFile, "./b.py"), "Display (active): scripts")
  CALL OK(HasText(outFile, "CATALYST_EXPORT_DIR"), &
          "Display (active): env")
  CALL OK(.NOT. HasText(outFile, "nPoints"), &
          "Display (active): no mesh data before Initiate")
  obj%isActive = math%no
END BLOCK

CALL DeleteFile(outFile)
CALL obj%DEALLOCATE()

CONTAINS

! Return true if a line of the file contains key.
FUNCTION HasText(fname, key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  LOGICAL :: ans
  !! true if found
  CHARACTER(1024) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  ans = .FALSE.
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, key) .GT. 0) THEN
      ans = .TRUE.
      EXIT readLoop
    END IF
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION HasText

! Delete a file.
SUBROUTINE DeleteFile(fname)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  INTEGER(I4B) :: unitNo

  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READWRITE")
  CLOSE (unitNo, STATUS="DELETE")
END SUBROUTINE DeleteFile

END PROGRAM main
