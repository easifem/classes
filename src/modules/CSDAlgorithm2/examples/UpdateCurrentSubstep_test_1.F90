!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetTotalSubstep, GetCurrentSubstep and
! UpdateCurrentSubstep of CSDAlgorithm2_
!
! The current substep runs from 1 to the number of substeps and goes
! back to 1 after the last one.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CSDAlgorithm2_Class, ONLY: CSDAlgorithm2_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(CSDAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the number of substeps is set by Initiate
BLOCK
  CALL obj%BatheMethod()
  CALL OK(obj%GetTotalSubstep() .EQ. 0, "zero substeps before Initiate")
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(obj%GetTotalSubstep() .EQ. 2, "Bathe has two substeps")
END BLOCK

! Test 2: Bathe method, the current substep goes 1, 2, 1
BLOCK
  CALL OK(obj%GetCurrentSubstep() .EQ. 1, "Bathe: first substep")
  CALL obj%UpdateCurrentSubstep()
  CALL OK(obj%GetCurrentSubstep() .EQ. 2, "Bathe: second substep")
  CALL obj%UpdateCurrentSubstep()
  CALL OK(obj%GetCurrentSubstep() .EQ. 1, "Bathe: back to the first")
END BLOCK

! Test 3: Newmark-beta method has one substep, which is always current
BLOCK
  CALL obj%NewmarkBetaMethod()
  CALL obj%Initiate(dt=0.1_DFP)
  CALL OK(obj%GetTotalSubstep() .EQ. 1, "Newmark has one substep")
  CALL obj%UpdateCurrentSubstep()
  CALL OK(obj%GetCurrentSubstep() .EQ. 1, "Newmark: stays at 1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
