!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the number of elements of a OneDimDomain
!
! GetTotalElements returns the number of elements in the domain.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: Initiate with totalElements
BLOCK
  TYPE(OneDimDomain_) :: obj
  CALL obj%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=10)
  CALL OK(obj%GetTotalElements() .EQ. 10, &
          "GetTotalElements: from totalElements")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: Initiate with elemLength gives length / elemLength elements
BLOCK
  TYPE(OneDimDomain_) :: obj
  CALL obj%Initiate(domain=[0.0_DFP, 3.0_DFP], elemLength=0.5_DFP)
  CALL OK(obj%GetTotalElements() .EQ. 6, &
          "GetTotalElements: from elemLength")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
