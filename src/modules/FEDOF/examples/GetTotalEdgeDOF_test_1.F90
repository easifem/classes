!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the degrees of freedom of an edge by its edge number
!
! GetTotalEdgeDOF(globalEdge) and GetEdgeDOF(globalEdge) take the edge
! number of the mesh. For H1 hierarchical basis of order p every edge has
! p - 1 DOFs. The edge DOFs come after the vertex DOFs, in increasing edge
! number, so edge ie owns tNodes + (ie - 1)(p - 1) + 1 to
! tNodes + ie (p - 1). A broken space has no edge DOFs.
!
! The mesh small_hexa8_mesh.h5 has two Hexahedron8 elements: 12 nodes and
! 20 edges.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_hexa8_mesh.h5"
INTEGER(I4B), PARAMETER :: tnodes = 12, tedges = 20
TYPE(FEDOF_) :: obj
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")

! Test 1: H1 spaces of order 1, 2 and 3
BLOCK
  INTEGER(I4B) :: ans(10), tsize, ie, ii, order, first
  LOGICAL(LGT) :: isTotal, isSize, isDOF

  DO order = 1, 3
    CALL obj%Initiate(baseContinuity="H1", &
                      baseInterpolation="Hierarchical", order=order, &
                      dom=dom)
    isTotal = math%yes
    isSize = math%yes
    isDOF = math%yes
    DO ie = 1, tedges
      isTotal = isTotal .AND. &
                (obj%GetTotalEdgeDOF(globalEdge=ie) .EQ. order - 1)
      CALL obj%GetEdgeDOF(globalEdge=ie, ans=ans, tsize=tsize)
      isSize = isSize .AND. (tsize .EQ. order - 1)
      first = tnodes + (ie - 1) * (order - 1)
      DO ii = 1, tsize
        isDOF = isDOF .AND. (ans(ii) .EQ. first + ii)
      END DO
    END DO
    CALL OK(isTotal, "H1: GetTotalEdgeDOF is p - 1")
    CALL OK(isSize, "H1: GetEdgeDOF writes p - 1 entries")
    CALL OK(isDOF, "H1: edge DOFs follow the vertex DOFs")
  END DO
END BLOCK

! Test 2: broken space
BLOCK
  INTEGER(I4B) :: ans(10), tsize, ie
  LOGICAL(LGT) :: isTotal, isSize

  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchical", &
                    isBrokenSpace=math%yes, order=3, dom=dom)
  isTotal = math%yes
  isSize = math%yes
  DO ie = 1, tedges
    isTotal = isTotal .AND. (obj%GetTotalEdgeDOF(globalEdge=ie) .EQ. 0)
    CALL obj%GetEdgeDOF(globalEdge=ie, ans=ans, tsize=tsize)
    isSize = isSize .AND. (tsize .EQ. 0)
  END DO
  CALL OK(isTotal, "broken: GetTotalEdgeDOF is zero")
  CALL OK(isSize, "broken: GetEdgeDOF writes nothing")
END BLOCK

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
