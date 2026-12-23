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
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

CHARACTER(*), PARAMETER :: tomlFileName = "LinSolver_test.toml"
CHARACTER(*), PARAMETER :: logFileName = "./Set_test_2_log.txt"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_), TARGET :: amat
TYPE(LinSolver_) :: solver
TYPE(TxtFile_) :: logFile
TYPE(String), ALLOCATABLE :: lines(:)
INTEGER(I4B) :: nerr, ii
LOGICAL(LGT) :: found

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL amat%Initiate(obj2=u)
CALL solver%ImportFromToml(filename=tomlFileName, tomlName="cgs")

! Test 1: Set raises one error; the messages go to a text file
CALL logFile%Initiate(filename=logFileName, status="REPLACE", &
                     action="WRITE")
CALL logFile%OPEN()
CALL e%SetLogFileUnit(logFile%GetUnitNo())
CALL e%SetLogActive(math%yes)
CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL solver%Set(amat=amat)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. expectedErrors, "CGS: one error in a debug build")
CALL e%SetStopOnError(math%yes)
CALL e%SetLogActive(math%no)
CALL logFile%DEALLOCATE()

! Test 2: the error message names the solver
CALL logFile%Initiate(filename=logFileName, status="OLD", action="READ")
CALL logFile%OPEN()
CALL logFile%READ(val=lines)
CALL logFile%DEALLOCATE(Delete=math%yes)
found = math%no
IF (ALLOCATED(lines)) THEN
  DO ii = 1, SIZE(lines)
    IF (INDEX(lines(ii)%chars(), "does not support the solver CGS") &
        .GT. 0) found = math%yes
  END DO
END IF
CALL OK(found .EQV. expectedErrors .EQ. 1, &
        "CGS: the message names the solver in a debug build")

CALL solver%DEALLOCATE()
CALL amat%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
IF (ALLOCATED(lines)) DEALLOCATE (lines)
END PROGRAM main
