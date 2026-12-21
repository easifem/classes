!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the mesh information of a OneDimDomain
!
! DisplayMeshInfo writes the message, the domain, the numbers of nodes
! and elements, the uniform flag and the size of elemLength. It does
! not write the node coordinates. This test writes to a file and reads
! the file back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./DisplayMeshInfo_test_1.txt"
TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4, &
                  elemLength=[0.4_DFP, 0.6_DFP, 0.6_DFP, 0.4_DFP])

BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="REPLACE", ACTION="WRITE")
  CALL obj%DisplayMeshInfo(msg="mesh info", unitno=unitNo)
  CLOSE (unitNo)
END BLOCK

! Test 1: the message is written
BLOCK
  CALL OK(FindLine(filename, "mesh info") .GT. 0, &
          "DisplayMeshInfo: message is written")
END BLOCK

! Test 2: the uniform flag and the sizes
BLOCK
  CALL OK(FindLine(filename, "isElemLengthUniform: FALSE") .GT. 0, &
          "DisplayMeshInfo: isElemLengthUniform")
  CALL OK(FindLine(filename, "totalElements:") .GT. 0, &
          "DisplayMeshInfo: totalElements")
  CALL OK(FindLine(filename, "totalNodes:") .GT. 0, &
          "DisplayMeshInfo: totalNodes")
  CALL OK(FindLine(filename, "elemLength size:") .GT. 0, &
          "DisplayMeshInfo: elemLength size")
END BLOCK

! Test 3: the node coordinates are not written
BLOCK
  CALL OK(FindLine(filename, "nodeCoord") .EQ. 0, &
          "DisplayMeshInfo: no nodeCoord")
END BLOCK

! Test 4: without a message
BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="REPLACE", ACTION="WRITE")
  CALL obj%DisplayMeshInfo(unitno=unitNo)
  CLOSE (unitNo)
  CALL OK(FindLine(filename, "isElemLengthUniform:") .GT. 0, &
          "DisplayMeshInfo: without a message")
END BLOCK

CALL obj%DEALLOCATE()

BLOCK
  INTEGER(I4B) :: unitNo
  OPEN (NEWUNIT=unitNo, FILE=filename, STATUS="OLD", ACTION="READWRITE")
  CLOSE (unitNo, STATUS="DELETE")
END BLOCK

CONTAINS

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

END PROGRAM main
