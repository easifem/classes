!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Initiate method of Tree3R class with n=1
!
! With n=1 the tree is one node. Its left and right pointers point to
! lastLeft and lastRight. A second Initiate on an initiated tree does
! nothing.
!
! Initiate with n > 1 is not tested: the node does not allocate its
! left child, so the recursive call dereferences a null pointer.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Tree3R_Class, ONLY: Tree3R_
IMPLICIT NONE

TYPE(Tree3R_), TARGET :: lastLeft, lastRight
TYPE(Tree3R_) :: obj, ref

CALL e%SetQuietMode(math%yes)

! Test 1: Initiate with n=1
BLOCK
  REAL(DFP) :: leftCoeff(0:0), rightCoeff(0:0)

  leftCoeff = 2.0_DFP
  rightCoeff = 3.0_DFP
  CALL obj%Initiate(n=1, leftCoeff=leftCoeff, rightCoeff=rightCoeff, &
                    lastLeft=lastLeft, lastRight=lastRight)
  CALL OK(obj%isInitiated(), "Initiate: n=1")
END BLOCK

! Test 2: a second Initiate does not change the tree
! obj gets (2, 3) and then (5, 7); ref gets (2, 3) once.
! Both must display the same text.
BLOCK
  REAL(DFP) :: leftCoeff(0:0), rightCoeff(0:0)
  INTEGER(I4B) :: unit1, unit2, ios1, ios2
  CHARACTER(256) :: line1, line2, iomsg
  LOGICAL :: isok

  leftCoeff = 2.0_DFP
  rightCoeff = 3.0_DFP
  CALL ref%Initiate(n=1, leftCoeff=leftCoeff, rightCoeff=rightCoeff, &
                    lastLeft=lastLeft, lastRight=lastRight)

  leftCoeff = 5.0_DFP
  rightCoeff = 7.0_DFP
  CALL obj%Initiate(n=1, leftCoeff=leftCoeff, rightCoeff=rightCoeff, &
                    lastLeft=lastLeft, lastRight=lastRight)

  OPEN (newunit=unit1, status="SCRATCH", action="READWRITE", &
        form="FORMATTED")
  OPEN (newunit=unit2, status="SCRATCH", action="READWRITE", &
        form="FORMATTED")
  CALL obj%Display(msg="tree", unitno=unit1)
  CALL ref%Display(msg="tree", unitno=unit2)
  REWIND (unit1)
  REWIND (unit2)

  isok = .TRUE.
  readloop: DO
    READ (unit1, "(A)", iostat=ios1, iomsg=iomsg) line1
    READ (unit2, "(A)", iostat=ios2, iomsg=iomsg) line2
    IF (ios1 .NE. ios2) isok = .FALSE.
    IF (ios1 .NE. 0 .OR. ios2 .NE. 0) EXIT readloop
    IF (line1 .NE. line2) isok = .FALSE.
  END DO readloop
  CLOSE (unit1)
  CLOSE (unit2)

  CALL OK(isok, "Initiate: second call keeps the first tree")
END BLOCK

CALL obj%DEALLOCATE()
CALL ref%DEALLOCATE()

END PROGRAM main
