!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a OneDimDomain
!
! Deallocate sets the domain to zero and the numbers of elements and
! nodes to zero. The object is not initiated anymore, so Display shows only
! the flag. A second Initiate after Deallocate works.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(domain=[1.0_DFP, 3.0_DFP], totalElements=4)

! Test 1: Deallocate resets the sizes and the domain
BLOCK
  REAL(DFP) :: dom(2)

  CALL obj%DEALLOCATE()
  dom = obj%GetDomain()
  CALL OK(obj%GetTotalElements() .EQ. 0, "Deallocate: totalElements")
  CALL OK(obj%GetTotalNodes() .EQ. 0, "Deallocate: totalNodes")
  CALL OK(ALL(ABS(dom) .LT. tol), "Deallocate: domain")
END BLOCK

! Test 2: Display shows that the object is not initiated
BLOCK
  INTEGER(I4B) :: unitno, iostat, tlines
  CHARACTER(256) :: aline, iomsg
  LOGICAL(LGT) :: isok

  OPEN (NEWUNIT=unitno, STATUS="SCRATCH", ACTION="READWRITE")
  CALL obj%Display(unitno=unitno)
  REWIND (unitno)
  isok = math%no
  tlines = 0
  readLoop: DO
    READ (unitno, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    IF (LEN_TRIM(aline) .GT. 0) tlines = tlines + 1
    isok = isok .OR. INDEX(aline, "isInit: FALSE") .GT. 0
  END DO readLoop
  CLOSE (unitno)
  CALL OK(isok, "Deallocate: isInit is false")
  CALL OK(tlines .EQ. 1, "Deallocate: nothing else to display")
END BLOCK

! Test 3: Initiate again after Deallocate
BLOCK
  CALL obj%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)
  CALL OK(obj%GetTotalNodes() .EQ. 3, "Deallocate: initiate again")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=2) - 0.5_DFP) .LT. tol, &
          "Deallocate: node coordinate after initiate again")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
