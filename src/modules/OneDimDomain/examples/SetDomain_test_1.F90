!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the domain of a OneDimDomain with SetDomain
!
! SetDomain only stores the end points. It does not change the element
! lengths or the node coordinates; use ChangeDomain for that.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: SetDomain on a new object
BLOCK
  TYPE(OneDimDomain_) :: obj
  REAL(DFP) :: dom(2)

  CALL obj%SetDomain(domain=[-1.0_DFP, 3.0_DFP])
  dom = obj%GetDomain()
  CALL OK(ALL(ABS(dom - [-1.0_DFP, 3.0_DFP]) .LT. tol), &
          "SetDomain: new object")
END BLOCK

! Test 2: SetDomain keeps the element length and nodes
BLOCK
  TYPE(OneDimDomain_) :: obj
  REAL(DFP) :: dom(2)

  CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4)
  CALL obj%SetDomain(domain=[0.0_DFP, 4.0_DFP])
  dom = obj%GetDomain()
  CALL OK(ABS(dom(2) - 4.0_DFP) .LT. tol, "SetDomain: new end point")
  CALL OK(ABS(obj%GetElemLength(globalElement=1) - 0.5_DFP) .LT. tol, &
          "SetDomain: elemLength unchanged")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=5) - 2.0_DFP) .LT. tol, &
          "SetDomain: nodes unchanged")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
