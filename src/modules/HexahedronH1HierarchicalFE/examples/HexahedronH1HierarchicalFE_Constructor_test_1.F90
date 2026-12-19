!> author: Vikas Sharma, Ph. D.
! date: 2026-10-29
! summary: Configured constructor of HexahedronH1HierarchicalFE_
!
! The constructor initiates the element. Order 2 on the cell, the faces
! and the edges gives 8 + 12 + 6 + 1 = 27 DOFs.
!
! Changes:
!
! - 2026-12-19: expects 27 DOFs; the old value was that of a quadrangle.

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronH1HierarchicalFE_Class, ONLY: &
  FE_ => HexahedronH1HierarchicalFE_
USE HexahedronH1HierarchicalFE_Class, ONLY: &
  NewFE => HexahedronH1HierarchicalFEPointer
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(FE_), POINTER :: ptr

ptr => NewFE(order=2_I4B, nsd=3_I4B, quadratureOrder=[6_I4B])
CALL OK(ASSOCIATED(ptr), "Configured constructor allocates a target")
CALL OK(ptr%isInit, "Target is initialized")
CALL OK(ptr%opt%GetTotalDOF() .EQ. 27_I4B, &
        "Constructor establishes quadratic DOFs")
CALL ptr%DEALLOCATE()
DEALLOCATE (ptr)
END PROGRAM main
