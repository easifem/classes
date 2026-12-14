!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Deallocate method of Topology class

PROGRAM main
USE GlobalData, ONLY: Line2
USE Test_Method, ONLY: OK
USE Topology_Class, ONLY: Topology_
IMPLICIT NONE

TYPE(Topology_) :: obj

! Test 1: Deallocate resets all components
CALL obj%Initiate(nptrs=[1, 2], name=Line2, xiDimension=1)
CALL obj%DEALLOCATE()
CALL OK(obj%GetNNE() .EQ. 0, "nne is 0")
CALL OK(obj%GetName() .EQ. 0, "name is 0")
CALL OK(obj%GetXiDimension() .EQ. 0, "xidimension is 0")

! Test 2: Deallocate on an empty object does nothing
CALL obj%DEALLOCATE()
CALL OK(obj%GetNNE() .EQ. 0, "second call: nne is 0")

END PROGRAM main
