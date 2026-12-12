!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Display the start, end and elapsed CPU time
!
! Display writes msg, then t1, t2 and t2 - t1 to the given unit.
! Here a scratch file is used, so the output can be read back.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CPUTime_Class, ONLY: CPUTime_
  USE ExceptionHandler_Class, ONLY: e
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(CPUTime_) :: obj
  INTEGER(I4B) :: unitno

  CALL e%SetQuietMode(math%yes)

  obj%t1 = 1.0_DFP
  obj%t2 = 3.0_DFP

  OPEN (NEWUNIT=unitno, STATUS="SCRATCH", ACTION="READWRITE", &
        FORM="FORMATTED")
  CALL obj%Display("cpu-time-report", unitno=unitno)

  ! Test 1: the message and the three labels are written
  BLOCK
    CHARACTER(256) :: aline
    CHARACTER(256) :: iomsg
    INTEGER(I4B) :: ios
    LOGICAL :: hasMsg, hasT1, hasT2, hasT

    hasMsg = .FALSE.
    hasT1 = .FALSE.
    hasT2 = .FALSE.
    hasT = .FALSE.
    REWIND (unitno)
    readLoop: DO
      READ (unitno, "(A)", IOSTAT=ios, IOMSG=iomsg) aline
      IF (ios .NE. 0) EXIT readLoop
      IF (INDEX(aline, "cpu-time-report") .GT. 0) hasMsg = .TRUE.
      IF (INDEX(aline, "t1:") .GT. 0) hasT1 = .TRUE.
      IF (INDEX(aline, "t2:") .GT. 0) hasT2 = .TRUE.
      IF (INDEX(ADJUSTL(aline), "t:") .EQ. 1) hasT = .TRUE.
    END DO readLoop
    CALL OK(hasMsg, "Display: message")
    CALL OK(hasT1 .AND. hasT2 .AND. hasT, "Display: t1, t2 and t")
  END BLOCK

  CLOSE (unitno)

END PROGRAM main
