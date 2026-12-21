!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a OneDimDomain in the three ways
!
! Initiate has three forms:
!
! - Initiate(domain, totalElements): uniform elements,
! - Initiate(domain, elemLength): uniform elements of a given length,
! - Initiate(domain, totalElements, elemLength(:)): one length per
!   element (or one length for all, if elemLength has size 1).
!
! The domain is [0, 2] in each case.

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

CALL e%SetQuietMode(math%yes)

! Test 1: Initiate(domain, totalElements)
BLOCK
  TYPE(OneDimDomain_) :: obj
  REAL(DFP) :: dom(2)

  CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4)
  dom = obj%GetDomain()
  CALL OK(ALL(ABS(dom - [0.0_DFP, 2.0_DFP]) .LT. tol), &
          "Initiate1: domain")
  CALL OK(obj%GetTotalElements() .EQ. 4, "Initiate1: totalElements")
  CALL OK(obj%GetTotalNodes() .EQ. 5, "Initiate1: totalNodes")
  CALL OK(ABS(obj%GetElemLength(globalElement=3) - 0.5_DFP) .LT. tol, &
          "Initiate1: elemLength")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=5) - 2.0_DFP) .LT. tol, &
          "Initiate1: last node")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: Initiate(domain, elemLength)
BLOCK
  TYPE(OneDimDomain_) :: obj

  CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], elemLength=0.25_DFP)
  CALL OK(obj%GetTotalElements() .EQ. 8, "Initiate2: totalElements")
  CALL OK(obj%GetTotalNodes() .EQ. 9, "Initiate2: totalNodes")
  CALL OK(ABS(obj%GetElemLength(globalElement=1) - 0.25_DFP) .LT. tol, &
          "Initiate2: elemLength")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=9) - 2.0_DFP) .LT. tol, &
          "Initiate2: last node")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: Initiate(domain, totalElements, elemLength(:)), one length
! per element
BLOCK
  TYPE(OneDimDomain_) :: obj
  REAL(DFP) :: want(5)
  INTEGER(I4B) :: ii
  LOGICAL(LGT) :: isok

  CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4, &
                    elemLength=[0.4_DFP, 0.6_DFP, 0.6_DFP, 0.4_DFP])
  CALL OK(obj%GetTotalElements() .EQ. 4, "Initiate3: totalElements")
  CALL OK(obj%GetTotalNodes() .EQ. 5, "Initiate3: totalNodes")
  CALL OK(ABS(obj%GetElemLength(globalElement=2) - 0.6_DFP) .LT. tol, &
          "Initiate3: elemLength(2)")

  want = [0.0_DFP, 0.4_DFP, 1.0_DFP, 1.6_DFP, 2.0_DFP]
  isok = .TRUE.
  DO ii = 1, 5
    isok = isok .AND. &
           ABS(obj%GetNodeCoord(globalNode=ii) - want(ii)) .LT. tol
  END DO
  CALL OK(isok, "Initiate3: node coordinates")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: Initiate(domain, totalElements, elemLength(:)), elemLength
! of size 1 means uniform elements
BLOCK
  TYPE(OneDimDomain_) :: obj

  CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4, &
                    elemLength=[0.5_DFP])
  CALL OK(obj%GetTotalElements() .EQ. 4, &
          "Initiate3 uniform: totalElements")
  CALL OK(ABS(obj%GetElemLength(globalElement=4) - 0.5_DFP) .LT. tol, &
          "Initiate3 uniform: elemLength")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=2) - 0.5_DFP) .LT. tol, &
          "Initiate3 uniform: node 2")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=5) - 2.0_DFP) .LT. tol, &
          "Initiate3 uniform: last node")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 5: Initiate(domain, elemLength) always ends at domain(2)
BLOCK
  TYPE(OneDimDomain_) :: obj

  ! 0.7 / 0.1 is just below 7
  CALL obj%Initiate(domain=[0.0_DFP, 0.7_DFP], elemLength=0.1_DFP)
  CALL OK(obj%GetTotalElements() .EQ. 7, "Initiate2: 0.7 / 0.1")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=8) - 0.7_DFP) .LT. tol, &
          "Initiate2: 0.7 / 0.1, last node")

  ! not a multiple
  CALL obj%Initiate(domain=[0.0_DFP, 1.0_DFP], elemLength=0.3_DFP)
  CALL OK(obj%GetTotalElements() .EQ. 3, "Initiate2: 1.0 / 0.3")
  CALL OK(ABS(obj%GetNodeCoord(globalNode=4) - 1.0_DFP) .LT. tol, &
          "Initiate2: 1.0 / 0.3, last node")

  ! longer than the domain
  CALL obj%Initiate(domain=[0.0_DFP, 1.0_DFP], elemLength=5.0_DFP)
  CALL OK(obj%GetTotalElements() .EQ. 1, "Initiate2: at least 1 element")
  CALL OK(ABS(obj%GetElemLength(globalElement=1) - 1.0_DFP) .LT. tol, &
          "Initiate2: length of the only element")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
