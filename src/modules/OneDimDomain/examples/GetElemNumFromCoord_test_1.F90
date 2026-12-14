!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Find the element that contains a point of a OneDimDomain
!
! GetElemNumFromCoord returns the number of the element that contains
! the point nodeCoord. It returns -1 if the point is outside the
! domain. A point on a node shared by two elements may give either of
! them; the domain ends give the first and the last element.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

! nodes: 0, 0.5, 0.75, 1.5, 2.0 (exact in binary)
CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4, &
                  elemLength=[0.5_DFP, 0.25_DFP, 0.75_DFP, 0.5_DFP])

! Test 1: points inside elements
BLOCK
  CALL OK(obj%GetElemNumFromCoord(nodeCoord=0.2_DFP) .EQ. 1, &
          "GetElemNumFromCoord: x = 0.2")
  CALL OK(obj%GetElemNumFromCoord(nodeCoord=0.6_DFP) .EQ. 2, &
          "GetElemNumFromCoord: x = 0.6")
  CALL OK(obj%GetElemNumFromCoord(nodeCoord=1.0_DFP) .EQ. 3, &
          "GetElemNumFromCoord: x = 1.0")
  CALL OK(obj%GetElemNumFromCoord(nodeCoord=1.9_DFP) .EQ. 4, &
          "GetElemNumFromCoord: x = 1.9")
END BLOCK

! Test 2: the domain ends
BLOCK
  CALL OK(obj%GetElemNumFromCoord(nodeCoord=0.0_DFP) .EQ. 1, &
          "GetElemNumFromCoord: start point")
  CALL OK(obj%GetElemNumFromCoord(nodeCoord=2.0_DFP) .EQ. 4, &
          "GetElemNumFromCoord: end point")
END BLOCK

! Test 3: a shared node gives one of its two elements
BLOCK
  INTEGER(I4B) :: iel
  iel = obj%GetElemNumFromCoord(nodeCoord=0.75_DFP)
  CALL OK(iel .EQ. 2 .OR. iel .EQ. 3, "GetElemNumFromCoord: x = 0.75")
END BLOCK

! Test 4: points outside the domain
BLOCK
  CALL OK(obj%GetElemNumFromCoord(nodeCoord=-0.1_DFP) .EQ. -1, &
          "GetElemNumFromCoord: left of domain")
  CALL OK(obj%GetElemNumFromCoord(nodeCoord=2.5_DFP) .EQ. -1, &
          "GetElemNumFromCoord: right of domain")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
