!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the length of an element of a OneDimDomain
!
! GetElemLength returns the length of element globalElement. For
! uniform elements every element has the same length.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: uniform elements
BLOCK
  TYPE(OneDimDomain_) :: obj
  CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4)
  CALL OK(ABS(obj%GetElemLength(globalElement=1) - 0.5_DFP) .LT. tol, &
          "GetElemLength: uniform, element 1")
  CALL OK(ABS(obj%GetElemLength(globalElement=4) - 0.5_DFP) .LT. tol, &
          "GetElemLength: uniform, element 4")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: one length per element
BLOCK
  TYPE(OneDimDomain_) :: obj
  CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4, &
                    elemLength=[0.4_DFP, 0.6_DFP, 0.7_DFP, 0.3_DFP])
  CALL OK(ABS(obj%GetElemLength(globalElement=1) - 0.4_DFP) .LT. tol, &
          "GetElemLength: element 1")
  CALL OK(ABS(obj%GetElemLength(globalElement=3) - 0.7_DFP) .LT. tol, &
          "GetElemLength: element 3")
  CALL OK(ABS(obj%GetElemLength(globalElement=4, islocal=math%yes) &
              - 0.3_DFP) .LT. tol, "GetElemLength: islocal")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
