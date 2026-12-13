!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing MdEncode method of Topology class

PROGRAM main
USE GlobalData, ONLY: Quadrangle4
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE Topology_Class, ONLY: Topology_
IMPLICIT NONE

TYPE(Topology_) :: obj

! Test 1: the table has the row titles and the node numbers
BLOCK
  TYPE(String) :: ans

  CALL obj%Initiate(nptrs=[11, 12, 13, 14], name=Quadrangle4, &
                    xiDimension=2)
  ans = obj%MdEncode()

  CALL OK(INDEX(ans%chars(), "Element type") .GT. 0, &
          "row Element type is present")
  CALL OK(INDEX(ans%chars(), "Quadrangle4") .GT. 0, &
          "name Quadrangle4 is present")
  CALL OK(INDEX(ans%chars(), "14") .GT. 0, "node 14 is present")
END BLOCK

! Test 2: without nptrs the table says NOT ALLOCATED
BLOCK
  TYPE(String) :: ans

  CALL obj%DEALLOCATE()
  ans = obj%MdEncode()
  CALL OK(INDEX(ans%chars(), "NOT ALLOCATED") .GT. 0, &
          "empty nptrs is NOT ALLOCATED")
END BLOCK

END PROGRAM main
