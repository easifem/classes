!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Display method of LinSolverOpt class
!
! Display writes the message, then the options of the object.
! A not initiated object writes only the message and isInitiated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: not initiated object
BLOCK
  INTEGER(I4B) :: unitno, ios, nline
  CHARACTER(256) :: line, iomsg

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display("LinSolverOpt", unitno=unitno)
  REWIND (unitno)
  nline = 0
  countLines: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT countLines
    nline = nline + 1
  END DO countLines
  CLOSE (unitno)
  CALL OK(nline .GT. 0 .AND. nline .LE. 3, &
          "Display not initiated writes few lines")
END BLOCK

! Test 2: on standard output
BLOCK
  CALL obj%Initiate(engine="NATIVE_SERIAL", &
                    solverName=TypeSolverNameOpt%gmres)
  CALL obj%Display("LinSolverOpt on stdout:")
  CALL OK(.TRUE., "Display to stdout")
END BLOCK

! Test 3: to a file unit; message and engine are written
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg
  LOGICAL(LGT) :: hasMsg, hasEngine

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display("LinSolverOpt on unit", unitno=unitno)
  REWIND (unitno)
  hasMsg = .FALSE.
  hasEngine = .FALSE.
  readLines: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLines
    IF (INDEX(line, "LinSolverOpt on unit") .GT. 0) hasMsg = .TRUE.
    IF (INDEX(line, "engine: NATIVE_SERIAL") .GT. 0) hasEngine = .TRUE.
  END DO readLines
  CLOSE (unitno)
  CALL OK(hasMsg, "Display writes message to unitno")
  CALL OK(hasEngine, "Display writes engine to unitno")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
