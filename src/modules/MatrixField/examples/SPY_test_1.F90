!> author: Vikas Sharma, Ph. D.
! date: 2026-12-04
! summary: Write the sparsity pattern of a matrix field
!
! The matrix field is initiated from the scalar field u (6 x 6). It has
! nnz = 28 nonzero entries.
!
! SPY(filename, ext="gp") writes two files. SPY_test_1.txt has three
! header lines and one line for each nonzero entry. SPY_test_1.gp is
! the gnuplot script that plots it. The test deletes both files.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixField_test.toml"
CHARACTER(*), PARAMETER :: filename = "SPY_test_1"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_) :: obj

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL obj%Initiate(obj2=u)

! Test 1: gnuplot data and script files
BLOCK
  LOGICAL(LGT) :: isExist
  INTEGER(I4B) :: unitNo, ios, nlines
  CHARACTER(256) :: line

  CALL obj%SPY(filename=filename, ext="gp")

  INQUIRE (FILE=filename//".gp", EXIST=isExist)
  CALL OK(isExist, "SPY: gnuplot script exists")
  INQUIRE (FILE=filename//".txt", EXIST=isExist)
  CALL OK(isExist, "SPY: data file exists")

  nlines = 0
  OPEN (NEWUNIT=unitNo, FILE=filename//".txt", STATUS="OLD", &
        ACTION="READ")
  DO
    READ (unitNo, "(A)", IOSTAT=ios) line
    IF (ios .NE. 0) EXIT
    nlines = nlines + 1
  END DO
  CLOSE (unitNo, STATUS="DELETE")
  CALL OK(nlines .EQ. 3 + 28, "SPY: 3 header lines and nnz = 28 lines")

  OPEN (NEWUNIT=unitNo, FILE=filename//".gp", STATUS="OLD")
  CLOSE (unitNo, STATUS="DELETE")
END BLOCK

CALL obj%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
