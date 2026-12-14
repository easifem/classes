!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a capillary model
!
! A Gardner model is imported from the table [gardner] of
! ImportFromToml_test_1.toml. Display writes the message, the name, the
! number of parameters and each parameter to the unit `unitNo`, here a
! text file.
!
! The tests check that the file holds the message and each parameter
! name, and that the imported model gives more lines than an empty one.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GardnerModel_Class, ONLY: GardnerModel_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "ImportFromToml_test_1.toml"
CHARACTER(*), PARAMETER :: outFileName = "./Display_test_1.txt"
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
TYPE(GardnerModel_) :: obj
INTEGER(I4B) :: nEmpty, nGardner

CALL e%SetQuietMode(math%yes)

! Test 1: an empty model
BLOCK
  LOGICAL(LGT) :: found(5)
  CALL DisplayToFile(nlines=nEmpty, found=found)
  CALL OK(found(1), "empty: message is written")
END BLOCK

! Test 2: the imported Gardner model
BLOCK
  LOGICAL(LGT) :: found(5)

  CALL GetValue(table=table, filename=tomlFileName)
  node => NULL()
  CALL toml_get(table, "gardner", node)
  CALL obj%ImportFromToml(table=node)

  CALL DisplayToFile(nlines=nGardner, found=found)
  CALL OK(found(1), "Gardner: message is written")
  CALL OK(ALL(found(2:5)), "Gardner: pe, pg, smin, smax are written")
  CALL OK(nGardner .GT. nEmpty, "Gardner: more lines than empty model")

  node => NULL()
  DEALLOCATE (table)
END BLOCK

CONTAINS

! Display obj to the file. found(1) is true if the message is in the
! file, found(2:5) if pe, pg, smin and smax are in it.
SUBROUTINE DisplayToFile(nlines, found)
  INTEGER(I4B), INTENT(OUT) :: nlines
  LOGICAL(LGT), INTENT(OUT) :: found(5)
  CHARACTER(4), PARAMETER :: keys(5) = ["cap:", "pe  ", "pg  ", &
                                        "smin", "smax"]
  INTEGER(I4B) :: unitNo, ios, ii
  CHARACTER(256) :: aline, iomsg

  OPEN (newunit=unitNo, file=outFileName, status="REPLACE", &
        action="WRITE")
  CALL obj%Display(msg="cap:", unitNo=unitNo)
  CLOSE (unitNo)

  nlines = 0
  found = .FALSE.
  OPEN (newunit=unitNo, file=outFileName, status="OLD", action="READ")
  readLoop: DO
    READ (unitNo, "(A)", iostat=ios, iomsg=iomsg) aline
    IF (ios .NE. 0) EXIT readLoop
    nlines = nlines + 1
    DO ii = 1, 5
      IF (INDEX(aline, TRIM(keys(ii))) .GT. 0) found(ii) = .TRUE.
    END DO
  END DO readLoop
  CLOSE (unitNo)
END SUBROUTINE DisplayToFile

END PROGRAM main
