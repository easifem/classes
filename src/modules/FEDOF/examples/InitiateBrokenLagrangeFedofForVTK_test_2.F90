!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Broken Lagrange FEDOF for VTK on a mesh with an inactive cell
!
! Local cell 1 of the mesh is deactivated before the FEDOF from is
! initiated. Local cell ii of from has the order 1 + MOD(ii - 1, 3).
! InitiateBrokenLagrangeFedofForVTK must give every active cell of the
! new FEDOF the order it has in from, and the inactive cell an empty
! block.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE ElemData_Class, ONLY: Elemdata_
USE ElemData_Class, ONLY: Elemdata_Set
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
CLASS(AbstractMesh_), POINTER :: meshptr => NULL()
TYPE(Elemdata_), POINTER :: elemptr => NULL()
INTEGER(I4B) :: tcells, iel
INTEGER(I4B), ALLOCATABLE :: cellOrder(:)

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, '')

meshptr => dom%GetMeshPointer()
tcells = meshptr%GetTotalElements()

elemptr => meshptr%GetElemDataPointer(globalElement=1, islocal=math%yes)
CALL Elemdata_Set(obj=elemptr, isActive=math%no)
elemptr => NULL()

ALLOCATE (cellOrder(tcells))
DO iel = 1, tcells
  cellOrder(iel) = 1 + MOD(iel - 1, 3)
END DO

CALL from%Initiate(order=cellOrder, dom=dom, baseContinuity="H1", &
                   baseInterpolation="Hierarchical", islocal=math%yes)

CALL obj%InitiateBrokenLagrangeFedofForVTK(from=from)

! Test 1: the inactive cell has an empty block
BLOCK
  CALL OK(obj%GetTotalCellDOF(globalCell=1, islocal=math%yes) .EQ. 0, &
          "inactive cell owns no DOF")
END BLOCK

! Test 2: active cells keep the order of from
BLOCK
  INTEGER(I4B) :: found(1), tsize, p, want
  LOGICAL(LGT) :: isOrder, isBlock

  isOrder = math%yes
  isBlock = math%yes
  want = 0
  DO iel = 2, tcells
    CALL obj%GetCellOrder(ans=found, tsize=tsize, globalElement=iel, &
                          islocal=math%yes)
    p = cellOrder(iel)
    isOrder = isOrder .AND. (found(1) .EQ. p)
    isBlock = isBlock .AND. &
              (obj%GetTotalCellDOF(globalCell=iel, islocal=math%yes) &
               .EQ. (p + 1) * (p + 2) / 2)
    want = want + (p + 1) * (p + 2) / 2
  END DO

  CALL OK(isOrder, "active cells keep the order of from")
  CALL OK(isBlock, "active cells own (p+1)(p+2)/2 DOFs")
  CALL OK(obj%GetTotalDOF() .EQ. want, &
          "total DOF is the sum of the active blocks")
END BLOCK

meshptr => NULL()
CALL obj%DEALLOCATE()
CALL from%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
