!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Deallocate method of Tree3R class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Tree3R_Class, ONLY: Tree3R_
IMPLICIT NONE

TYPE(Tree3R_), TARGET :: lastLeft, lastRight
TYPE(Tree3R_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate of a new tree does nothing
CALL obj%DEALLOCATE()
CALL OK(.NOT. obj%isInitiated(), "Deallocate: new tree")

! Test 2: Deallocate an initiated tree
BLOCK
  REAL(DFP) :: leftCoeff(0:0), rightCoeff(0:0)

  leftCoeff = 1.0_DFP
  rightCoeff = 1.0_DFP
  CALL obj%Initiate(n=1, leftCoeff=leftCoeff, rightCoeff=rightCoeff, &
                    lastLeft=lastLeft, lastRight=lastRight)
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isInitiated(), "Deallocate: initiated tree")
END BLOCK

! Test 3: the tree can be initiated again after Deallocate
BLOCK
  REAL(DFP) :: leftCoeff(0:0), rightCoeff(0:0)

  leftCoeff = 4.0_DFP
  rightCoeff = 6.0_DFP
  CALL obj%Initiate(n=1, leftCoeff=leftCoeff, rightCoeff=rightCoeff, &
                    lastLeft=lastLeft, lastRight=lastRight)
  CALL OK(obj%isInitiated(), "Deallocate: Initiate again")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
