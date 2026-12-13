!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a broken Lagrange FEDOF for VTK output
!
! InitiateBrokenLagrangeFedofForVTK makes, from a FEDOF called from, a
! broken H1 Lagrange FEDOF on the same domain. Each cell keeps the order
! it has in from. A Triangle3 cell of order p owns (p+1)(p+2)/2 DOFs.
!
! The FEDOF from is a hierarchical H1 space. Its local cell ii has the
! order 1 + MOD(ii - 1, 3), so the orders 1, 2 and 3 are all present.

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

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
TYPE(FEDOF_) :: from, obj
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile
INTEGER(I4B) :: tcells, iel
INTEGER(I4B), ALLOCATABLE :: cellOrder(:)

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, '')

tcells = dom%GetTotalElements()
ALLOCATE (cellOrder(tcells))
DO iel = 1, tcells
  cellOrder(iel) = 1 + MOD(iel - 1, 3)
END DO

CALL from%Initiate(order=cellOrder, dom=dom, baseContinuity="H1", &
                   baseInterpolation="Hierarchical", islocal=math%yes)

CALL obj%InitiateBrokenLagrangeFedofForVTK(from=from)

! Test 1: kind of the new space
BLOCK
  CALL OK(obj%IsInitiated(), "VTK FEDOF is initiated")
  CALL OK(obj%GetIsBrokenSpace(), "VTK FEDOF is a broken space")
  CALL OK(obj%GetCaseName() .EQ. "H1LAGR", "VTK FEDOF is H1 Lagrange")
  CALL OK(obj%GetTotalVertexDOF() .EQ. 0, "no shared vertex DOFs")
  CALL OK(obj%GetTotalCells() .EQ. tcells, "same number of cells")
  CALL OK(ASSOCIATED(obj%GetMeshPointer(), from%GetMeshPointer()), &
          "same mesh as from")
END BLOCK

! Test 2: cell orders and cell blocks
BLOCK
  INTEGER(I4B) :: found(1), tsize, p, want
  LOGICAL(LGT) :: isOrder, isBlock

  isOrder = math%yes
  isBlock = math%yes
  want = 0
  DO iel = 1, tcells
    CALL obj%GetCellOrder(ans=found, tsize=tsize, globalElement=iel, &
                          islocal=math%yes)
    p = cellOrder(iel)
    isOrder = isOrder .AND. (found(1) .EQ. p)
    isBlock = isBlock .AND. &
              (obj%GetTotalCellDOF(globalCell=iel, islocal=math%yes) &
               .EQ. (p + 1) * (p + 2) / 2)
    want = want + (p + 1) * (p + 2) / 2
  END DO

  CALL OK(isOrder, "each cell keeps the order of from")
  CALL OK(isBlock, "each cell owns (p+1)(p+2)/2 DOFs")
  CALL OK(obj%GetTotalDOF() .EQ. want, "total DOF is the sum of blocks")
END BLOCK

CALL obj%DEALLOCATE()
CALL from%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
