!> author: Shion Shimizu
! date: 2026-12-18
! summary: ImportFromToml prints the table only if printToml is true
!
! Reads the table [algoK] of ImportFromToml_test_1.toml. The display unit
! is set to a scratch file, so that the test can read the printed table.
! The table is printed only in a debug build.

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: DisplayProfileTerminal
USE Display_Method, ONLY: setDisplayProfile
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
LOGICAL(LGT), PARAMETER :: isDebug = .TRUE.
#else
LOGICAL(LGT), PARAMETER :: isDebug = .FALSE.
#endif

CHARACTER(*), PARAMETER :: filename = "ImportFromToml_test_1.toml"
TYPE(AbstractStfemAlgorithm2_) :: obj
LOGICAL(LGT) :: isPrinted

CALL e%SetQuietMode(math%yes)

! Test 1: printToml = .TRUE. prints the table in a debug build
BLOCK
  CALL ImportAndCapture(isPrinted, printToml=math%yes)
  CALL OK(isPrinted .EQV. isDebug, "printToml = .TRUE. prints the table")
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
  !! true if the output has the key scalingOpt
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: printToml
  !! passed to ImportFromToml
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL setDisplayProfile(DisplayProfileTerminal, unit=unitno)

  CALL obj%ImportFromToml(tomlName="algoK", filename=filename, &
                          printToml=printToml)

  CALL setDisplayProfile(DisplayProfileTerminal)

  isFound = .FALSE.
  REWIND (unitno)
  readLines: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLines
    IF (INDEX(line, "scalingOpt") .GT. 0) isFound = .TRUE.
  END DO readLines
  CLOSE (unitno)
END SUBROUTINE ImportAndCapture

END PROGRAM main
