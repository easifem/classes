!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Display method of Topology class

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Line2
USE Test_Method, ONLY: OK
USE Topology_Class, ONLY: Topology_
IMPLICIT NONE

TYPE(Topology_) :: obj

CALL obj%Initiate(nptrs=[3, 8], name=Line2, xiDimension=1)

! Test 1: Display writes the message, the type and the xidimension
BLOCK
  INTEGER(I4B) :: unitno

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="edge topology", unitno=unitno)
  REWIND (unitno)
  CALL OK(HasLine(unitno, "edge topology"), "message is written")
  REWIND (unitno)
  CALL OK(HasLine(unitno, "Element type : Line2"), "type is written")
  REWIND (unitno)
  CALL OK(HasLine(unitno, "xidimension : 1"), "xidimension is written")
  CLOSE (unitno)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Returns true if a line of the file contains text
FUNCTION HasLine(unitno, text) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitno
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL(LGT) :: ans

  CHARACTER(256) :: aline, msg
  INTEGER(I4B) :: ios

  ans = .FALSE.
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=msg) aline
    IF (ios .NE. 0) EXIT readloop
    IF (INDEX(aline, text) .GT. 0) THEN
      ans = .TRUE.
      EXIT readloop
    END IF
  END DO readloop
END FUNCTION HasLine

END PROGRAM main
