!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: ImportFromToml prints the table if printToml is true
!
! Reads ImportFromToml_test_3.toml. The display unit is set to a
! scratch file, so that the test can read the printed table.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeElemNameOpt
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_3.toml"
TYPE(TriangleH1LagrangeFE_) :: obj
LOGICAL(LGT) :: isPrinted

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = .TRUE. prints the table and initiates the element
BLOCK
  CALL ImportAndCapture(isPrinted, printToml=math%yes)
  CALL OK(isPrinted, "printToml = .TRUE. prints the table")
  CALL OK(obj%GetBaseContinuity() .EQ. "H1", &
          "printToml = .TRUE. reads baseContinuity")
END BLOCK

! Test 2: printToml = .FALSE. prints nothing
BLOCK
  CALL ImportAndCapture(isPrinted, printToml=math%no)
  CALL OK(.NOT. isPrinted, "printToml = .FALSE. prints nothing")
END BLOCK

! Test 3: nothing is printed without printToml
BLOCK
  CALL ImportAndCapture(isPrinted)
  CALL OK(.NOT. isPrinted, "no printToml prints nothing")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Imports obj from the toml file and looks for a key in the output
SUBROUTINE ImportAndCapture(isFound, printToml)
  LOGICAL(LGT), INTENT(OUT) :: isFound
  !! true if the output has the key baseContinuity
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
  !! passed to ImportFromToml
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL setDisplayProfile(DisplayProfileTerminal, unit=unitno)

  CALL obj%ImportFromToml(tomlName="finite_element", filename=filename, &
                          printToml=printToml, &
                          elemType=TypeElemNameOpt%Triangle, nsd=2_I4B)

  CALL setDisplayProfile(DisplayProfileTerminal)

  isFound = .FALSE.
  REWIND (unitno)
  readLines: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLines
    IF (INDEX(line, "baseContinuity") .GT. 0) isFound = .TRUE.
  END DO readLines
  CLOSE (unitno)
END SUBROUTINE ImportAndCapture

END PROGRAM main
