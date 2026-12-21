!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the element lengths of a OneDimDomain
!
! SetElemLength has two forms:
!
! - SetElemLength(value(:)) sets the whole array. One value means that all
!   elements have this length.
! - SetElemLength(indx, value) sets the length of one element of an
!   object with one length per element.
!
! Neither form computes the node coordinates; call SetNodeCoord.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: SetElemLength(value(:)) on a new object
BLOCK
  TYPE(OneDimDomain_) :: obj

  CALL obj%SetTotalElements(totalElements=3)
  CALL obj%SetElemLength([0.5_DFP, 1.0_DFP, 1.5_DFP])
  CALL OK(ABS(obj%GetElemLength(globalElement=1) - 0.5_DFP) .LT. tol, &
          "SetElemLength1: element 1")
  CALL OK(ABS(obj%GetElemLength(globalElement=3) - 1.5_DFP) .LT. tol, &
          "SetElemLength1: element 3")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: SetElemLength(indx, value) changes one element
BLOCK
  TYPE(OneDimDomain_) :: obj

  CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4, &
                    elemLength=[0.4_DFP, 0.6_DFP, 0.6_DFP, 0.4_DFP])
  CALL obj%SetElemLength(indx=2, VALUE=0.8_DFP)
  CALL OK(ABS(obj%GetElemLength(globalElement=2) - 0.8_DFP) .LT. tol, &
          "SetElemLength2: element 2 changed")
  CALL OK(ABS(obj%GetElemLength(globalElement=3) - 0.6_DFP) .LT. tol, &
          "SetElemLength2: element 3 unchanged")

  ! the nodes move only after SetNodeCoord
  CALL OK(ABS(obj%GetNodeCoord(globalNode=3) - 1.0_DFP) .LT. tol, &
          "SetElemLength2: node 3 before SetNodeCoord")
  CALL obj%SetNodeCoord()
  CALL OK(ABS(obj%GetNodeCoord(globalNode=3) - 1.2_DFP) .LT. tol, &
          "SetElemLength2: node 3 after SetNodeCoord")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: SetElemLength(value(:)) on an initiated object
BLOCK
  TYPE(OneDimDomain_) :: obj

  CALL obj%Initiate(domain=[0.0_DFP, 2.0_DFP], totalElements=4)
  CALL obj%SetElemLength([0.4_DFP, 0.6_DFP, 0.7_DFP, 0.3_DFP])
  CALL OK(ABS(obj%GetElemLength(globalElement=3) - 0.7_DFP) .LT. tol, &
          "uniform to one length per element")
  CALL obj%SetNodeCoord()
  CALL OK(ABS(obj%GetNodeCoord(globalNode=4) - 1.7_DFP) .LT. tol, &
          "uniform to one length per element: node 4")

  CALL obj%SetElemLength([0.5_DFP])
  CALL OK(ABS(obj%GetElemLength(globalElement=4) - 0.5_DFP) .LT. tol, &
          "back to uniform")
  CALL obj%SetNodeCoord()
  CALL OK(ABS(obj%GetNodeCoord(globalNode=4) - 1.5_DFP) .LT. tol, &
          "back to uniform: node 4")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
