!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Testing Display method of Topology class without node numbers

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Line2
USE Test_Method, ONLY: OK
USE Topology_Class, ONLY: Topology_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: noNptrs = "nptrs : NOT ALLOCATED"

! Test 1: a new topology has no node numbers
BLOCK
  TYPE(Topology_) :: obj

  CALL OK(DisplayHas(obj, "empty"), "new object: message is written")
  CALL OK(DisplayHas(obj, "xidimension : 0"), &
          "new object: xidimension is written")
  CALL OK(DisplayHas(obj, noNptrs), "new object: nptrs NOT ALLOCATED")
END BLOCK

! Test 2: a topology with node numbers, then the same one deallocated
BLOCK
  TYPE(Topology_) :: obj

  CALL obj%Initiate(nptrs=[3, 8], name=Line2, xiDimension=1)
  CALL OK(.NOT. DisplayHas(obj, "NOT ALLOCATED"), &
          "initiated object: nptrs is allocated")
  CALL OK(DisplayHas(obj, "8"), "initiated object: node 8 is written")

  CALL obj%DEALLOCATE()
  CALL OK(DisplayHas(obj, noNptrs), &
          "deallocated object: nptrs NOT ALLOCATED")
END BLOCK

CONTAINS

! Returns true if a line that Display writes contains text
FUNCTION DisplayHas(obj, text) RESULT(ans)
  TYPE(Topology_), INTENT(IN) :: obj
  !! topology to display
  CHARACTER(*), INTENT(IN) :: text
  !! text to look for
  LOGICAL(LGT) :: ans
  !! result of the search

  CHARACTER(256) :: aline, msg
  INTEGER(I4B) :: ios, unitno

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="empty", unitno=unitno)
  REWIND (unitno)

  ans = .FALSE.
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=msg) aline
    IF (ios .NE. 0) EXIT readloop
    IF (INDEX(aline, text) .GT. 0) THEN
      ans = .TRUE.
      EXIT readloop
    END IF
  END DO readloop
  CLOSE (unitno)
END FUNCTION DisplayHas

END PROGRAM main
