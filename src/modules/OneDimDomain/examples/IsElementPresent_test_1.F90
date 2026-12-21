!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Check if an element number is in a OneDimDomain
!
! IsElementPresent returns true when globalElement lies between 1 and the
! number of elements.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=4)

! Test 1: elements in the domain
BLOCK
  CALL OK(obj%IsElementPresent(globalElement=1), &
          "IsElementPresent: element 1")
  CALL OK(obj%IsElementPresent(globalElement=4, islocal=math%yes), &
          "IsElementPresent: element 4")
END BLOCK

! Test 2: element numbers out of range
BLOCK
  CALL OK(.NOT. obj%IsElementPresent(globalElement=5), &
          "IsElementPresent: element 5")
  CALL OK(.NOT. obj%IsElementPresent(globalElement=0), &
          "IsElementPresent: element 0")
  CALL OK(.NOT. obj%IsElementPresent(globalElement=-1), &
          "IsElementPresent: element -1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
