!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Write DataSet tags with WriteDataSetTag
!
! WriteDataSetTag writes one self-closing DataSet tag inside the
! Collection. The tag has the attributes part, group, timestep and
! file, in this order. Without part and group, it writes part="0"
! and group="". This test writes two tags and reads them back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE PVDFile_Class, ONLY: PVDFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./WriteDataSetTag_test_1.pvd"
TYPE(PVDFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%InitiatePVDFile(filename=filename, mode="NEW")
CALL obj%WriteDataSetTag(currentTime=0.5_DFP, filename="out_1.vtu")
CALL obj%WriteDataSetTag(currentTime=1.5_DFP, filename="out_2.vtu", &
                         part=2, group="solid")
CALL obj%CLOSE()

! Test 1: DataSet tag with the default part and group
BLOCK
  CHARACTER(4096) :: aline
  CHARACTER(256) :: tstr
  REAL(DFP) :: t

  aline = GetLine(filename, FindLine(filename, 'file="out_1.vtu"'))
  CALL OK(aline(1:8) .EQ. '<DataSet', "WriteDataSetTag: tag name")
  CALL OK(GetAttr(aline, "part") .EQ. "0", &
          "WriteDataSetTag: default part is 0")
  CALL OK(GetAttr(aline, "group") .EQ. "", &
          "WriteDataSetTag: default group is empty")
  tstr = GetAttr(aline, "timestep")
  READ (tstr, *) t
  CALL OK(ABS(t - 0.5_DFP) .LT. 1.0E-10_DFP, &
          "WriteDataSetTag: timestep")
  CALL OK(INDEX(aline, '/>') .GT. 0, "WriteDataSetTag: self-closing")
END BLOCK

! Test 2: DataSet tag with part and group
BLOCK
  CHARACTER(4096) :: aline
  CHARACTER(256) :: tstr
  REAL(DFP) :: t

  aline = GetLine(filename, FindLine(filename, 'file="out_2.vtu"'))
  CALL OK(GetAttr(aline, "part") .EQ. "2", "WriteDataSetTag: part")
  CALL OK(GetAttr(aline, "group") .EQ. "solid", &
          "WriteDataSetTag: group")
  tstr = GetAttr(aline, "timestep")
  READ (tstr, *) t
  CALL OK(ABS(t - 1.5_DFP) .LT. 1.0E-10_DFP, &
          "WriteDataSetTag: timestep with part and group")
END BLOCK

! Test 3: attribute order is part, group, timestep, file
BLOCK
  CHARACTER(4096) :: aline
  INTEGER(I4B) :: i1, i2, i3, i4

  aline = GetLine(filename, FindLine(filename, 'file="out_1.vtu"'))
  i1 = INDEX(aline, 'part=')
  i2 = INDEX(aline, 'group=')
  i3 = INDEX(aline, 'timestep=')
  i4 = INDEX(aline, 'file=')
  CALL OK(i1 .GT. 0, "WriteDataSetTag: part is present")
  CALL OK(i2 .GT. i1, "WriteDataSetTag: group after part")
  CALL OK(i3 .GT. i2, "WriteDataSetTag: timestep after group")
  CALL OK(i4 .GT. i3, "WriteDataSetTag: file after timestep")
END BLOCK

! Test 4: DataSet tags are inside the Collection, in call order
BLOCK
  INTEGER(I4B) :: n0, n1, n2, n3

  n0 = FindLine(filename, '<Collection>')
  n1 = FindLine(filename, 'file="out_1.vtu"')
  n2 = FindLine(filename, 'file="out_2.vtu"')
  n3 = FindLine(filename, '</Collection>')
  CALL OK(n1 .GT. n0, "WriteDataSetTag: first tag after <Collection>")
  CALL OK(n2 .GT. n1, "WriteDataSetTag: second tag after first")
  CALL OK(n3 .GT. n2, "WriteDataSetTag: </Collection> after tags")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

! Return the value of attribute attr in aline, without quotes.
FUNCTION GetAttr(aline, attr) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: aline
  !! the line with the tag
  CHARACTER(*), INTENT(IN) :: attr
  !! attribute name
  CHARACTER(:), ALLOCATABLE :: ans
  !! attribute value
  INTEGER(I4B) :: i1, i2

  ans = ""
  i1 = INDEX(aline, ' '//attr//'="')
  IF (i1 .EQ. 0) RETURN
  i1 = i1 + LEN(attr) + 3
  i2 = INDEX(aline(i1:), '"')
  ans = aline(i1:i1 + i2 - 2)
END FUNCTION GetAttr

! Return the number of the first line that contains key; 0 if none.
FUNCTION FindLine(fname, key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  INTEGER(I4B) :: ans
  !! line number
  CHARACTER(4096) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat, lineNo

  ans = 0
  lineNo = 0
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    lineNo = lineNo + 1
    IF (INDEX(aline, key) .GT. 0) THEN
      ans = lineNo
      EXIT readLoop
    END IF
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION FindLine

! Return line lineNo of a file, without leading blanks.
FUNCTION GetLine(fname, lineNo) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: fname
  !! file name
  INTEGER(I4B), INTENT(IN) :: lineNo
  !! line number
  CHARACTER(4096) :: ans
  !! the line
  INTEGER(I4B) :: unitNo, ii

  ans = ""
  OPEN (NEWUNIT=unitNo, FILE=fname, STATUS="OLD", ACTION="READ")
  DO ii = 1, lineNo
    READ (unitNo, "(A)") ans
  END DO
  CLOSE (unitNo)
  ans = ADJUSTL(ans)
END FUNCTION GetLine

END PROGRAM main
