!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Display a Vector_ to a unit
!
! Display writes to a scratch file, which is read back line by line.
!
! The tests check that tSize, the values and the DOF data go to the
! file too, not to standard output.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FPL, ONLY: FPL_Finalize
USE FPL, ONLY: FPL_Init
USE FPL, ONLY: ParameterList_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE Vector_Class, ONLY: Vector_
IMPLICIT NONE

TYPE(Vector_) :: obj
TYPE(ParameterList_) :: param
INTEGER(I4B) :: ierr

CALL e%SetQuietMode(math%yes)
CALL FPL_Init()
CALL param%Initiate()
ierr = param%Set(key="tNodes", VALUE=[3_I4B])
ierr = param%Set(key="names", VALUE="U")
CALL obj%Initiate(param)

! Test 1: tSize, realVec and dof go to unitNo
BLOCK
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: iunit, ios
  LOGICAL(LGT) :: hasSize, hasVec, hasDof

  hasSize = .FALSE.
  hasVec = .FALSE.
  hasDof = .FALSE.

  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL obj%Display(msg="my vector", unitNo=iunit)
  REWIND (iunit)
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, "# tSize :") .GT. 0) hasSize = .TRUE.
    IF (INDEX(line, "# realVec :") .GT. 0) hasVec = .TRUE.
    IF (INDEX(line, "# dof :") .GT. 0) hasDof = .TRUE.
  END DO readLoop
  CLOSE (iunit)

  CALL OK(hasSize, "Display: tSize in unitNo")
  CALL OK(hasVec, "Display: realVec in unitNo")
  CALL OK(hasDof, "Display: dof in unitNo")
END BLOCK

CALL obj%DEALLOCATE()
CALL param%DEALLOCATE()
CALL FPL_Finalize()
END PROGRAM main
