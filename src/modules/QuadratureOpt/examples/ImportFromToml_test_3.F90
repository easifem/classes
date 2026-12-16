!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Names of the quadrature types after ImportFromToml
!
! The file ImportFromToml_test_1.toml gives the quadrature types in mixed
! case, for example "GaussLegendreLobatto". The object stores the names in
! upper case, as the Set methods do. Display writes one name per
! direction. This test writes to a file and counts the names.
!
! printToml=.TRUE. prints the table to the screen. With .FALSE. the
! routine prints nothing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFile = "./ImportFromToml_test_1.toml"
CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_3.txt"
TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: one name for all directions; the table is not printed
BLOCK
  CALL obj%ImportFromToml(tomlName="quadOpt1", filename=tomlFile, &
                          printToml=math%no)
  CALL OK(CountName("GAUSSLEGENDRELOBATTO") .EQ. 3, &
          "ImportFromToml: [quadOpt1] names in upper case")
  CALL OK(CountName("GaussLegendre") .EQ. 0, &
          "ImportFromToml: [quadOpt1] no name in mixed case")
END BLOCK

! Test 2: one name per direction, direction 3 keeps the default
! "GAUSSLEGENDRE"; the table is printed
BLOCK
  CALL obj%ImportFromToml(tomlName="quadOpt2", filename=tomlFile, &
                          printToml=math%yes)
  CALL OK(CountName("GAUSSLEGENDRE") .EQ. 3, &
          "ImportFromToml: [quadOpt2] names in upper case")
  CALL OK(CountName("GAUSSLEGENDRELOBATTO") .EQ. 1, &
          "ImportFromToml: [quadOpt2] name of direction 2")
  CALL OK(CountName("GaussLegendre") .EQ. 0, &
          "ImportFromToml: [quadOpt2] no name in mixed case")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Display the options and count the lines that contain name.
FUNCTION CountName(name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: name
  !! name to look for
  INTEGER(I4B) :: ans
  !! number of lines
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  ans = 0
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="REPLACE", &
        ACTION="READWRITE")
  CALL obj%Display(msg="options", unitNo=unitNo)
  REWIND (unitNo)
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, name) .GT. 0) ans = ans + 1
  END DO readLoop
  CLOSE (unitNo, STATUS="DELETE")
END FUNCTION CountName

END PROGRAM main
