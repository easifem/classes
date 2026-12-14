!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the content of a VTKHDF file
!
! Display writes the message and the state of the object to a unit.
! An object which is not initiated shows "VtkHDF5File NOT Initiated".
! An initiated object shows the vtkType, the sizes of the grid and the
! names of the data arrays. The output is written to a text file and
! read back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFileOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
USE VtkHDF5File_Class, ONLY: VtkHDF5File_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Display_test_1.vtkhdf", &
                           txtname = "Display_test_1.txt"
TYPE(VtkHDF5File_) :: obj
REAL(DFP) :: points(3, 4)

CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! one quadrangle
points = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                  1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
                 [3, 4])

! Test 1: an object which is not initiated
BLOCK
  INTEGER(I4B) :: unitno
  OPEN (NEWUNIT=unitno, FILE=txtname, STATUS="REPLACE", &
        ACTION="WRITE")
  CALL obj%Display("Test 1", unitno=unitno)
  CLOSE (unitno)
  CALL OK(HasText(txtname, "Test 1"), "Display: message")
  CALL OK(HasText(txtname, "NOT Initiated"), "Display: not initiated")
END BLOCK

! Test 2: an object with a grid and a data array
BLOCK
  INTEGER(I4B) :: unitno
  CALL obj%InitiateVTKHDF5(filename=filename, mode=TypeFileOpt%new, &
                           vtkType="UnstructuredGrid")
  CALL obj%WriteUnstructuredGrid(points, [0, 1, 2, 3], [0, 4], [9_INT8])
  CALL obj%WritePointData(NAME="pressure", VALUE=points(1, :))

  OPEN (NEWUNIT=unitno, FILE=txtname, STATUS="REPLACE", &
        ACTION="WRITE")
  CALL obj%Display("Test 2", unitno=unitno)
  CLOSE (unitno)
  CALL obj%DEALLOCATE()

  CALL OK(.NOT. HasText(txtname, "NOT Initiated"), "Display: initiated")
  CALL OK(HasText(txtname, "UnstructuredGrid"), "Display: vtkType")
  CALL OK(HasText(txtname, "nPoints"), "Display: nPoints")
  CALL OK(HasText(txtname, "pressure"), "Display: name of array")
END BLOCK

CONTAINS

! Returns true if a line of the text file contains text
FUNCTION HasText(fname, text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname, text
  LOGICAL :: ans
  CHARACTER(256) :: line, msg
  INTEGER(I4B) :: unitno, ios

  ans = .FALSE.
  OPEN (NEWUNIT=unitno, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitno, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, text) .GT. 0) THEN
      ans = .TRUE.
      EXIT readLoop
    END IF
  END DO readLoop
  CLOSE (unitno)
END FUNCTION HasText

END PROGRAM main
