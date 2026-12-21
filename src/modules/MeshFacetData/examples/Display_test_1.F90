!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display of MeshFacetData before and after Initiate
!
! The test writes to a scratch file and counts the lines with a label.
! For each of the four arrays there is one line "<name> Allocated: ".
! The line "<name>: " comes only when the array is allocated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MeshFacetData_Class, ONLY: MeshFacetData_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: names(4) = [CHARACTER(18) :: &
                                       "masterCellNumber", &
                                       "masterLocalFacetID", &
                                       "slaveCellNumber", &
                                       "slaveLocalFacetID"]
TYPE(MeshFacetData_) :: obj
INTEGER(I4B) :: unitno, ii

CALL e%SetQuietMode(math%yes)

! Test 1: Display of an empty object prints the flags, but no array
OPEN (NEWUNIT=unitno, STATUS="scratch", ACTION="readwrite")
CALL obj%Display("empty MeshFacetData:", unitno=unitno)
CALL OK(CountLines("empty MeshFacetData:") .EQ. 1, "empty: msg")
DO ii = 1, SIZE(names)
  CALL OK(CountLines(TRIM(names(ii))//" Allocated:") .EQ. 1, &
          "empty: flag of "//TRIM(names(ii)))
  CALL OK(CountLines(TRIM(names(ii))//":") .EQ. 0, &
          "empty: no data of "//TRIM(names(ii)))
END DO
CALL OK(CountLines("elementType") .EQ. 0, "empty: no elementType")
CLOSE (unitno)

! Test 2: Display of an initiated object prints the flags and the arrays
CALL obj%Initiate(n=2)
obj%masterMesh = 1
obj%slaveMesh = 2
obj%masterCellNumber = [10, 11]
obj%slaveCellNumber = [20, 21]
obj%masterLocalFacetID = [1, 2]
obj%slaveLocalFacetID = [3, 1]

OPEN (NEWUNIT=unitno, STATUS="scratch", ACTION="readwrite")
CALL obj%Display("initiated MeshFacetData:", unitno=unitno)
CALL OK(CountLines("masterMesh:") .EQ. 1, "initiated: masterMesh")
CALL OK(CountLines("slaveMesh:") .EQ. 1, "initiated: slaveMesh")
DO ii = 1, SIZE(names)
  CALL OK(CountLines(TRIM(names(ii))//" Allocated:") .EQ. 1, &
          "initiated: flag of "//TRIM(names(ii)))
  CALL OK(CountLines(TRIM(names(ii))//":") .EQ. 1, &
          "initiated: data of "//TRIM(names(ii)))
END DO
CALL OK(CountLines("elementType") .EQ. 0, "initiated: no elementType")
CLOSE (unitno)

CALL obj%DEALLOCATE()

CONTAINS

! Number of lines of the scratch file that contain label
FUNCTION CountLines(label) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: label
  INTEGER(I4B) :: ans
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: ios

  ans = 0
  REWIND (unitno)
  readloop: DO
    READ (unitno, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    IF (INDEX(line, label) .GT. 0) ans = ans + 1
  END DO readloop
END FUNCTION CountLines

END PROGRAM main
