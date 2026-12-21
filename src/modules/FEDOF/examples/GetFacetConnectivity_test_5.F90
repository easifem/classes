!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Facet DOFs on a mesh of quadratic triangles
!
! A facet of a Triangle6 cell has two vertices and a mid-side node. The
! mid-side node belongs to the geometry and owns no DOF. For an H1 space
! of order p the facet has 2 vertex DOFs and p - 1 face DOFs. The test
! checks this count for the orders 1 to 3 and every facet of the mesh
! small_tri6_mesh.h5. It also checks that these DOFs belong to the cell.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri6_mesh.h5"
TYPE(FEDOF_) :: obj
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile
INTEGER(I4B) :: facetCon(32), cellCon(64), tFacet, tCell, order, iel, &
                iface, ii
LOGICAL(LGT) :: isSize, isCell

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")

DO order = 1, 3
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchical", &
                    order=order, dom=dom)
  isSize = math%yes
  isCell = math%yes
  DO iel = 1, obj%GetTotalCells()
    CALL obj%GetConnectivity_(ans=cellCon, tsize=tCell, opt="All", &
                              globalElement=iel, islocal=math%yes)
    DO iface = 1, 3
      CALL obj%GetFacetConnectivity_(ans=facetCon, tsize=tFacet, &
                                     globalElement=iel, islocal=math%yes, &
                                     localFaceNumber=iface)
      isSize = isSize .AND. (tFacet .EQ. order + 1)
      DO ii = 1, tFacet
        isCell = isCell .AND. ANY(cellCon(1:tCell) .EQ. facetCon(ii))
      END DO
    END DO
  END DO
  CALL OK(isSize, "order "//ToString(order)//": order + 1 facet DOFs")
  CALL OK(isCell, "order "//ToString(order)//": facet DOFs of the cell")
END DO

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
