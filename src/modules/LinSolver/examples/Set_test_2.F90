!> author: Shion Shimizu
! date: 2026-12-16
! summary: Set raises an error for a solver that LinSolver_ does not support
!
! The table [cgs] of LinSolver_test.toml asks for CGS. LinSolverOpt_
! knows this name, but LinSolver_ has no CGS solver. In a debug build Set
! must raise one error, and the message must contain the name. A release
! build has no checks. The test passes in both (easifem/classes#1320).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinSolver_Class, ONLY: LinSolver_
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

CHARACTER(*), PARAMETER :: tomlFileName = "LinSolver_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_), TARGET :: amat
TYPE(LinSolver_) :: solver
INTEGER(I4B) :: nerr, logUnit, ios
LOGICAL(LGT) :: found
CHARACTER(512) :: line, msg

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL amat%Initiate(obj2=u)
CALL solver%ImportFromToml(filename=tomlFileName, tomlName="cgs")

! Test 1: Set raises one error; the messages go to a scratch file
OPEN (NEWUNIT=logUnit, STATUS="SCRATCH", ACTION="READWRITE")
CALL e%SetLogFileUnit(logUnit)
CALL e%SetLogActive(math%yes)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL solver%Set(amat=amat)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. expectedErrors, "CGS: one error in a debug build")
CALL e%SetStopOnError(math%yes)
CALL e%SetLogActive(math%no)

! Test 2: the error message names the solver
found = math%no
REWIND (logUnit)
readLoop: DO
  READ (logUnit, "(A)", IOSTAT=ios, IOMSG=msg) line
  IF (ios .NE. 0) EXIT readLoop
  IF (INDEX(line, "does not support the solver CGS") .GT. 0) found = math%yes
END DO readLoop
CLOSE (logUnit)
CALL OK(found .EQV. expectedErrors .EQ. 1, &
        "CGS: the message names the solver in a debug build")

CALL solver%DEALLOCATE()
CALL amat%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
