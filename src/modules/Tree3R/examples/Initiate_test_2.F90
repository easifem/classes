!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Testing Initiate method of Tree3R class with n > 1
!
! For n > 1 the node allocates its left child (term n-1). Its right
! child is the node of term n-2. Display walks the tree, so the
! number of "left=" and "right=" lines shows the shape of the tree.
! For n = 2 both counts are 2; for n = 3 both counts are 4.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Tree3R_Class, ONLY: Tree3R_
IMPLICIT NONE

TYPE(Tree3R_), TARGET :: lastLeft, lastRight
TYPE(Tree3R_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Initiate with n=2 (reproducer of issue #884)
BLOCK
  REAL(DFP) :: leftCoeff(0:1), rightCoeff(0:1)
  INTEGER(I4B) :: nleft, nright

  leftCoeff = 1.0_DFP
  rightCoeff = 2.0_DFP
  CALL obj%Initiate(n=2, leftCoeff=leftCoeff, rightCoeff=rightCoeff, &
                    lastLeft=lastLeft, lastRight=lastRight)
  CALL OK(obj%isInitiated(), "Initiate: n=2")

  CALL CountChildren(obj, nleft, nright)
  CALL OK(nleft .EQ. 2, "Initiate: n=2 left children")
  CALL OK(nright .EQ. 2, "Initiate: n=2 right children")

  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isInitiated(), "Initiate: n=2 Deallocate")
END BLOCK

! Test 2: Initiate with n=3
BLOCK
  REAL(DFP) :: leftCoeff(0:2), rightCoeff(0:2)
  INTEGER(I4B) :: nleft, nright

  leftCoeff = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  rightCoeff = [4.0_DFP, 5.0_DFP, 6.0_DFP]
  CALL obj%Initiate(n=3, leftCoeff=leftCoeff, rightCoeff=rightCoeff, &
                    lastLeft=lastLeft, lastRight=lastRight)
  CALL OK(obj%isInitiated(), "Initiate: n=3")

  CALL CountChildren(obj, nleft, nright)
  CALL OK(nleft .EQ. 4, "Initiate: n=3 left children")
  CALL OK(nright .EQ. 4, "Initiate: n=3 right children")

  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isInitiated(), "Initiate: n=3 Deallocate")
END BLOCK

! Test 3: the tree can be built again after Deallocate
BLOCK
  REAL(DFP) :: leftCoeff(0:2), rightCoeff(0:2)

  leftCoeff = 1.0_DFP
  rightCoeff = 1.0_DFP
  CALL obj%Initiate(n=3, leftCoeff=leftCoeff, rightCoeff=rightCoeff, &
                    lastLeft=lastLeft, lastRight=lastRight)
  CALL OK(obj%isInitiated(), "Initiate: n=3 again")
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

!----------------------------------------------------------------------------
!                                                             CountChildren
!----------------------------------------------------------------------------

SUBROUTINE CountChildren(tree, nleft, nright)
  TYPE(Tree3R_), INTENT(IN) :: tree
  !! tree to print
  INTEGER(I4B), INTENT(OUT) :: nleft
  !! number of "left=" lines
  INTEGER(I4B), INTENT(OUT) :: nright
  !! number of "right=" lines

  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE", &
        form="FORMATTED")
  CALL tree%Display(msg="tree", unitno=unitno)
  REWIND (unitno)

  nleft = 0
  nright = 0
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    IF (INDEX(line, "left=") .GT. 0) nleft = nleft + 1
    IF (INDEX(line, "right=") .GT. 0) nright = nright + 1
  END DO readloop
  CLOSE (unitno)
END SUBROUTINE CountChildren

END PROGRAM main
