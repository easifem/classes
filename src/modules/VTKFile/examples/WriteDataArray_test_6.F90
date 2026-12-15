!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Write data arrays with the attribute NumberOfTuples
!
! With isTuples=.TRUE., WriteDataArray writes the number of tuples of
! the data in the attribute NumberOfTuples. Arrays of FieldData need
! it. The attribute NumberOfComponents is also present when the data
! has more than one component.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTK_ASCII
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
USE VTKFile_Class, ONLY: VTKFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteDataArray_test_6.vtu"
REAL(DFP), PARAMETER :: a(3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
INTEGER(I4B), PARAMETER :: b(6) = [1, 2, 3, 4, 5, 6]
REAL(DFP), PARAMETER :: c(2, 4) = 1.0_DFP

TYPE(VTKFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiateVTKFile(filename=filename, mode="NEW", &
                         dataFormat=VTK_ASCII, &
                         dataStructureType=VTK_UNSTRUCTUREDGRID)
CALL obj%WriteFieldData(action=String("OPEN"))
CALL obj%WriteDataArray(name=String("a"), x=a, isTuples=math%yes)
CALL obj%WriteDataArray(name=String("b"), x=b, isTuples=math%yes, &
                        numberOfComponents=3_I4B)
CALL obj%WriteDataArray(name=String("c"), x=c, isTuples=math%yes)
CALL obj%WriteDataArray(name=String("xyz"), x=a, y=a, z=a, &
                        isTuples=math%yes)
CALL obj%WriteDataArray(name=String("d"), x=c)
CALL obj%WriteFieldData(action=String("CLOSE"))
CALL obj%CLOSE()

! Test 1: rank 1, one component; NumberOfComponents is absent
CALL CheckTag(name="a", tuples="3", components="", &
              msg="WriteDataArray (isTuples, rank 1)")

! Test 2: rank 1, two tuples with three components
CALL CheckTag(name="b", tuples="2", components="3", &
              msg="WriteDataArray (isTuples, numberOfComponents)")

! Test 3: rank 2, each column is a tuple
CALL CheckTag(name="c", tuples="4", components="2", &
              msg="WriteDataArray (isTuples, rank 2)")

! Test 4: coordinates, each point is a tuple
CALL CheckTag(name="xyz", tuples="3", components="3", &
              msg="WriteDataArray (isTuples, xyz)")

! Test 5: without isTuples the tag has no NumberOfTuples
CALL CheckTag(name="d", tuples="", components="2", &
              msg="WriteDataArray (no isTuples)")

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

! Check the two attributes of a data array; "" if it is absent.
SUBROUTINE CheckTag(name, tuples, components, msg)
  CHARACTER(*), INTENT(IN) :: name
  !! name of the data array
  CHARACTER(*), INTENT(IN) :: tuples
  !! expected value of NumberOfTuples
  CHARACTER(*), INTENT(IN) :: components
  !! expected value of NumberOfComponents
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the checks
  CHARACTER(4096) :: aline

  aline = FindLine(filename, 'Name="'//name//'"')
  CALL OK(LEN_TRIM(aline) .GT. 0, msg//": tag")
  CALL OK(AttrValue(aline, "NumberOfTuples") .EQ. tuples, &
          msg//": NumberOfTuples")
  CALL OK(AttrValue(aline, "NumberOfComponents") .EQ. components, &
          msg//": NumberOfComponents")
END SUBROUTINE CheckTag

! Return the first line that contains key; blank if none.
FUNCTION FindLine(fname, key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  CHARACTER(4096) :: ans
  !! the line
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  ans = ""
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (INDEX(aline, key) .GT. 0) THEN
      ans = aline
      EXIT readLoop
    END IF
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION FindLine

! Return the value of attribute name in aline, without the quotes
! and without leading or trailing blanks; blank if it is absent.
FUNCTION AttrValue(aline, name) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: aline
  !! a line with a tag
  CHARACTER(*), INTENT(IN) :: name
  !! attribute name
  CHARACTER(256) :: ans
  !! attribute value
  INTEGER(I4B) :: i1, i2

  ans = ""
  i1 = INDEX(aline, " "//name//'="')
  IF (i1 .EQ. 0) RETURN
  i1 = i1 + LEN(name) + 3
  i2 = INDEX(aline(i1:), '"')
  IF (i2 .LE. 1) RETURN
  ans = ADJUSTL(aline(i1:i1 + i2 - 2))
END FUNCTION AttrValue

END PROGRAM main
