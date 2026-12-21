!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Move a OneDimDomain to a new domain
!
! ChangeDomain sets the domain, keeps the number of elements and
! computes the node coordinates again. It scales the element lengths, so
! the last node is at the new end point.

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

CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4)
CALL obj%ChangeDomain(domain=[1.0_DFP, 5.0_DFP])

! Test 1: the domain and the number of elements
BLOCK
  REAL(DFP) :: dom(2)
  dom = obj%GetDomain()
  CALL OK(ALL(ABS(dom - [1.0_DFP, 5.0_DFP]) .LT. tol), &
          "ChangeDomain: domain")
  CALL OK(obj%GetTotalElements() .EQ. 4, "ChangeDomain: totalElements")
END BLOCK

! Test 2: the new element length
BLOCK
  CALL OK(ABS(obj%GetElemLength(globalElement=1) - 1.0_DFP) .LT. tol, &
          "ChangeDomain: elemLength")
END BLOCK

! Test 3: the new node coordinates
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok
  isok = .TRUE.
  DO ii = 1, 5
    isok = isok .AND. ABS(obj%GetNodeCoord(globalNode=ii) &
                          - REAL(ii, DFP)) .LT. tol
  END DO
  CALL OK(isok, "ChangeDomain: node coordinates")
END BLOCK

! Test 4: elements of different lengths
BLOCK
  CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=2, &
                    elemLength=[0.5_DFP, 1.5_DFP])
  CALL obj%ChangeDomain(domain=[1.0_DFP, 5.0_DFP])
  CALL OK(ABS(obj%GetElemLength(globalElement=1) - 1.0_DFP) .LT. tol, &
          "different lengths: element 1")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=2) - 2.0_DFP) .LT. tol, &
          "different lengths: node 2")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=3) - 5.0_DFP) .LT. tol, &
          "different lengths: last node")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
