!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: DisplayCellOrder prints the message first
!
! The test writes the cell orders to a scratch file and reads the lines
! back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom
INTEGER(I4B) :: unitno
CHARACTER(64) :: line

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)
CALL obj%Initiate(order=[1, 2], mesh=dom, baseContinuity="H1", &
                  baseInterpolation="Hierarchical", islocal=math%yes)

OPEN (NEWUNIT=unitno, STATUS="scratch", ACTION="readwrite")
CALL obj%DisplayCellOrder("cell order:", unitno=unitno, full=math%yes)
REWIND (unitno)
READ (unitno, "(A)") line
CALL OK(INDEX(line, "cell order:") .GT. 0, "message")
READ (unitno, "(A)") line
CALL OK(INDEX(line, "cellOrder ALLOCATED:") .GT. 0, "allocation status")
CLOSE (unitno)

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
