!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing isInitiated method of Tree3R class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Tree3R_Class, ONLY: Tree3R_
IMPLICIT NONE

! The leaves are declared in the main program, so they live as long
! as the tree that points to them.
TYPE(Tree3R_), TARGET :: lastLeft, lastRight
TYPE(Tree3R_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new tree is not initiated
CALL OK(.NOT. obj%isInitiated(), "isInitiated: new tree")

! Test 2: after Initiate with n=1 the tree is initiated
BLOCK
  REAL(DFP) :: leftCoeff(0:0), rightCoeff(0:0)

  leftCoeff = 2.0_DFP
  rightCoeff = 3.0_DFP
  CALL obj%Initiate(n=1, leftCoeff=leftCoeff, rightCoeff=rightCoeff, &
                    lastLeft=lastLeft, lastRight=lastRight)
  CALL OK(obj%isInitiated(), "isInitiated: after Initiate")
END BLOCK

! Test 3: the leaves themselves are not initiated
CALL OK(.NOT. lastLeft%isInitiated(), "isInitiated: leaf")

! Test 4: after Deallocate the tree is not initiated
CALL obj%DEALLOCATE()
CALL OK(.NOT. obj%isInitiated(), "isInitiated: after Deallocate")

END PROGRAM main
