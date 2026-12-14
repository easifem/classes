!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Testing Deallocate method of Tree3R class with borrowed leaves
!
! The nodes passed as lastLeft and lastRight to Initiate are borrowed.
! Deallocate must not change them. Here the leaves are themselves
! initiated trees, so a reset would make them not initiated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Tree3R_Class, ONLY: Tree3R_
IMPLICIT NONE

TYPE(Tree3R_), TARGET :: leaf1, leaf2, lastLeft, lastRight
TYPE(Tree3R_) :: obj
REAL(DFP) :: a1(0:0), b1(0:0), a3(0:2), b3(0:2)

CALL e%SetQuietMode(math%yes)

a1 = 1.0_DFP
b1 = 2.0_DFP
a3 = 1.0_DFP
b3 = 2.0_DFP

! lastLeft and lastRight are initiated trees of one node
CALL lastLeft%Initiate(n=1, leftCoeff=a1, rightCoeff=b1, &
                       lastLeft=leaf1, lastRight=leaf2)
CALL lastRight%Initiate(n=1, leftCoeff=a1, rightCoeff=b1, &
                        lastLeft=leaf1, lastRight=leaf2)

! Test 1: Deallocate of a tree with n=1 keeps the leaves
CALL obj%Initiate(n=1, leftCoeff=a1, rightCoeff=b1, &
                  lastLeft=lastLeft, lastRight=lastRight)
CALL obj%DEALLOCATE()
CALL OK(.NOT. obj%isInitiated(), "Deallocate: n=1 tree reset")
CALL OK(lastLeft%isInitiated(), "Deallocate: n=1 keeps lastLeft")
CALL OK(lastRight%isInitiated(), "Deallocate: n=1 keeps lastRight")

! Test 2: Deallocate of a tree with n=3 keeps the leaves
CALL obj%Initiate(n=3, leftCoeff=a3, rightCoeff=b3, &
                  lastLeft=lastLeft, lastRight=lastRight)
CALL obj%DEALLOCATE()
CALL OK(.NOT. obj%isInitiated(), "Deallocate: n=3 tree reset")
CALL OK(lastLeft%isInitiated(), "Deallocate: n=3 keeps lastLeft")
CALL OK(lastRight%isInitiated(), "Deallocate: n=3 keeps lastRight")

! Test 3: two trees share the leaves; resetting one keeps the other
BLOCK
  TYPE(Tree3R_) :: other

  CALL obj%Initiate(n=2, leftCoeff=a3(0:1), rightCoeff=b3(0:1), &
                    lastLeft=lastLeft, lastRight=lastRight)
  CALL other%Initiate(n=2, leftCoeff=a3(0:1), rightCoeff=b3(0:1), &
                      lastLeft=lastLeft, lastRight=lastRight)
  CALL other%DEALLOCATE()
  CALL OK(obj%isInitiated(), "Deallocate: other tree kept")
  CALL OK(lastLeft%isInitiated(), "Deallocate: shared lastLeft kept")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: the leaves go out of scope before the tree (issue #885)
BLOCK
  TYPE(Tree3R_), TARGET :: shortLeft, shortRight

  CALL obj%Initiate(n=1, leftCoeff=a1, rightCoeff=b1, &
                    lastLeft=shortLeft, lastRight=shortRight)
END BLOCK
CALL obj%DEALLOCATE()
CALL OK(.NOT. obj%isInitiated(), "Deallocate: leaves out of scope")

CALL lastLeft%DEALLOCATE()
CALL lastRight%DEALLOCATE()

END PROGRAM main
