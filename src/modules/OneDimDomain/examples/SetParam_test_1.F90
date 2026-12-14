!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the parameters of a new OneDimDomain with SetParam
!
! SetParam sets each argument that is present: domain, totalElements,
! totalNodes and elemLength. It only stores the values; call
! SetNodeCoord afterwards to compute the node coordinates.
!
! SetParam is meant for an object that has no elemLength yet (a new
! object, or one after Deallocate). Use one length per element.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetParam(domain=[0.0_DFP, 2.0_DFP], totalElements=4, &
                  totalNodes=5, &
                  elemLength=[0.4_DFP, 0.6_DFP, 0.6_DFP, 0.4_DFP])

! Test 1: the values are stored
BLOCK
  REAL(DFP) :: dom(2)
  dom = obj%GetDomain()
  CALL OK(ALL(ABS(dom - [0.0_DFP, 2.0_DFP]) .LT. tol), &
          "SetParam: domain")
  CALL OK(obj%GetTotalElements() .EQ. 4, "SetParam: totalElements")
  CALL OK(obj%GetTotalNodes() .EQ. 5, "SetParam: totalNodes")
  CALL OK(ABS(obj%GetElemLength(globalElement=3) - 0.6_DFP) .LT. tol, &
          "SetParam: elemLength(3)")
END BLOCK

! Test 2: SetNodeCoord uses the stored values
BLOCK
  CALL obj%SetNodeCoord()
  CALL OK(ABS(obj%GetNodeCoord(globalNode=3) - 1.0_DFP) .LT. tol, &
          "SetParam: node 3 after SetNodeCoord")
END BLOCK

! Test 3: a call with only totalNodes changes only totalNodes
BLOCK
  CALL obj%SetParam(totalNodes=7)
  CALL OK(obj%GetTotalNodes() .EQ. 7, "SetParam: only totalNodes")
  CALL OK(obj%GetTotalElements() .EQ. 4, &
          "SetParam: totalElements unchanged")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
