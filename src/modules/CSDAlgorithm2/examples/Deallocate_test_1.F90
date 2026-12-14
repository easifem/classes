!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Deallocate and Display of CSDAlgorithm2_
!
! Deallocate resets every parameter to its default and deallocates the
! coefficients. Display writes the content to a unit.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CSDAlgorithm2_Class, ONLY: CSDAlgorithm2_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(CSDAlgorithm2_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%NewmarkBetaMethod(beta=0.3_DFP, gamma=0.6_DFP, form="A")
CALL obj%SetForceEvaluation("evaluate")
CALL obj%Initiate(dt=0.1_DFP)

! Test 1: Display writes the content of an initiated object
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: aline, iomsg

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display("CSDAlgorithm2_", unitno=unitno)
  REWIND (unitno)
  READ (unitno, "(A)", iostat=ios, iomsg=iomsg) aline
  CLOSE (unitno)
  CALL OK(ios .EQ. 0, "Display writes to the unit")
  CALL OK(INDEX(aline, "CSDAlgorithm2_") .GT. 0, &
          "Display writes msg first")
END BLOCK

! Test 2: Deallocate resets the parameters
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(obj%name .EQ. "BATH", "name is BATH")
  CALL OK(obj%GetForm() .EQ. "U", "form is U")
  CALL OK(obj%GetForceEvaluation() .EQ. "I", "forceEvaluation is I")
  CALL OK(.NOT. obj%IsInitiated(), "not initiated")
  CALL OK(ABS(obj%beta - 0.25_DFP) .LT. tol, "beta is 0.25")
  CALL OK(ABS(obj%gamma - 0.5_DFP) .LT. tol, "gamma is 0.5")
  CALL OK(ABS(obj%dt) .LT. tol, "dt is 0")
END BLOCK

! Test 3: Deallocate deallocates the coefficients
BLOCK
  CALL OK(obj%GetTotalSubstep() .EQ. 0, "zero substeps")
  CALL OK(.NOT. ALLOCATED(obj%tanmat), "tanmat is deallocated")
  CALL OK(.NOT. ALLOCATED(obj%initialGuess_zero), &
          "initialGuess_zero is deallocated")
END BLOCK

! Test 4: Deallocate on a fresh object does nothing harmful
BLOCK
  TYPE(CSDAlgorithm2_) :: fresh
  CALL fresh%DEALLOCATE()
  CALL OK(fresh%GetTotalSubstep() .EQ. 0, "Deallocate a fresh object")
END BLOCK

END PROGRAM main
