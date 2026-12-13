!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the local element number of a OneDimDomain
!
! A OneDimDomain is not split between processes, so the local element
! number equals the global element number.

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
  CALL OK(obj%GetLocalElemNumber(globalElement=1) .EQ. 1, &
          "GetLocalElemNumber: element 1")
  CALL OK(obj%GetLocalElemNumber(globalElement=5) .EQ. 5, &
          "GetLocalElemNumber: element 5")
END BLOCK

! Test 2: islocal does not change the result
BLOCK
  CALL OK(obj%GetLocalElemNumber(globalElement=3, islocal=math%yes) &
          .EQ. 3, "GetLocalElemNumber: islocal")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
