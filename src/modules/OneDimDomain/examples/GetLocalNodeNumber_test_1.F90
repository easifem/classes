!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the local node number of a OneDimDomain
!
! A OneDimDomain is not split between processes, so the local node
! number equals the global node number.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=5)

! Test 1: local number equals global number
BLOCK
  CALL OK(obj%GetLocalNodeNumber(globalNode=1) .EQ. 1, &
          "GetLocalNodeNumber: node 1")
  CALL OK(obj%GetLocalNodeNumber(globalNode=6) .EQ. 6, &
          "GetLocalNodeNumber: node 6")
END BLOCK

! Test 2: islocal does not change the result
BLOCK
  CALL OK(obj%GetLocalNodeNumber(globalNode=4, islocal=math%yes) &
          .EQ. 4, "GetLocalNodeNumber: islocal")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
