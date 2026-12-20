!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Coordinates of a mesh whose file does not list nodes as 1, 2, 3
!
! A Gmsh file can list the nodes in any order and can skip numbers. The
! HDF5 mesh file keeps the order of the coordinates and stores in
! local_nptrs the column of each node. The mesh must use it.
!
! Both meshes cover [0, 2] x [0, 1] with two Quadrangle4 elements. They
! list the nodes from the largest number to the smallest:
!
!   two_quads_reversed          two_quads_sparse
!   1 ---- 2 ---- 3             2 ---- 4 ---- 6
!   |  21  |  22  |             |  21  |  22  |
!   6 ---- 5 ---- 4            12 --- 10 ---- 8
!
! The coordinates are checked for all three ways to read them: by
! dimension, by group, and with GetNodeCoord from the file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! coordinates of the nodes, sorted by node number
REAL(DFP), PARAMETER :: expected(3, 6) = RESHAPE( &
                        [0.0_DFP, 1.0_DFP, 0.0_DFP, &
                         1.0_DFP, 1.0_DFP, 0.0_DFP, &
                         2.0_DFP, 1.0_DFP, 0.0_DFP, &
                         2.0_DFP, 0.0_DFP, 0.0_DFP, &
                         1.0_DFP, 0.0_DFP, 0.0_DFP, &
                         0.0_DFP, 0.0_DFP, 0.0_DFP], [3, 6])

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! Test 1: nodes 1 to 6, listed from 6 to 1
CALL CheckMesh("two_quads_reversed", [1_I4B, 2_I4B, 3_I4B, 4_I4B, 5_I4B, &
                                      6_I4B])

! Test 2: nodes 2, 4, ..., 12, listed from 12 to 2
CALL CheckMesh("two_quads_sparse", [2_I4B, 4_I4B, 6_I4B, 8_I4B, 10_I4B, &
                                    12_I4B])

CONTAINS

!----------------------------------------------------------------------------
!                                                                 CheckMesh
!----------------------------------------------------------------------------

SUBROUTINE CheckMesh(name, nodes)
  CHARACTER(*), INTENT(IN) :: name
  !! mesh file in meshdata, without the extension
  INTEGER(I4B), INTENT(IN) :: nodes(6)
  !! node numbers in increasing order

  TYPE(FEMesh_) :: obj
  TYPE(HDF5File_) :: meshfile
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  CHARACTER(:), ALLOCATABLE :: h5Name

  h5Name = "Import_test_1_"//name//".h5"
  CALL MakeFile("./meshdata/"//name//".msh.txt", h5Name, meshfile)

  CALL obj%Initiate(hdf5=meshfile, DIM=2_I4B)
  CALL CheckCoord(obj, nodes, name//", dim")

  CALL obj%GetNodeCoord(nodeCoord=xij, hdf5=meshfile, group="")
  CALL OK(ALL(SHAPE(xij) .EQ. [3, 6]), name//", file: shape")
  CALL OK(ALL(ABS(xij - expected) .LT. tol), name//", file: coordinates")
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(hdf5=meshfile, group="/surfaceEntities_1")
  CALL CheckCoord(obj, nodes, name//", group")
  CALL obj%DEALLOCATE()

  CALL meshfile%DEALLOCATE()
  CALL DeleteFile(h5Name)
END SUBROUTINE CheckMesh

!----------------------------------------------------------------------------
!                                                                CheckCoord
!----------------------------------------------------------------------------

SUBROUTINE CheckCoord(obj, nodes, msg)
  TYPE(FEMesh_), INTENT(INOUT) :: obj
  !! mesh to check
  INTEGER(I4B), INTENT(IN) :: nodes(6)
  !! node numbers in increasing order
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the case

  INTEGER(I4B) :: ii, tsize
  REAL(DFP) :: x(3)
  LOGICAL :: same(6)

  CALL OK(obj%GetTotalNodes() .EQ. 6_I4B, msg//": total nodes")
  DO ii = 1, 6
    x = 0.0_DFP
    CALL obj%GetNodeCoord(nodeCoord=x, tsize=tsize, globalNode=nodes(ii))
    same(ii) = ALL(ABS(x(1:2) - expected(1:2, ii)) .LT. tol)
  END DO
  CALL OK(ALL(same), msg//": coordinates")
END SUBROUTINE CheckCoord

!----------------------------------------------------------------------------
!                                                                  MakeFile
!----------------------------------------------------------------------------

! Read a Gmsh text mesh and write it to an HDF5 file, left open.

SUBROUTINE MakeFile(mshName, h5Name, meshfile)
  CHARACTER(*), INTENT(IN) :: mshName
  !! Gmsh mesh file to read
  CHARACTER(*), INTENT(IN) :: h5Name
  !! HDF5 file to write
  TYPE(HDF5File_), INTENT(INOUT) :: meshfile
  !! HDF5 mesh file

  TYPE(MSHFile_) :: source

  CALL source%Initiate(filename=mshName, STATUS="OLD", ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL meshfile%Initiate(filename=h5Name, mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL source%Export(hdf5=meshfile, group="")
  CALL source%DEALLOCATE()
END SUBROUTINE MakeFile

!----------------------------------------------------------------------------
!                                                                DeleteFile
!----------------------------------------------------------------------------

SUBROUTINE DeleteFile(filename)
  CHARACTER(*), INTENT(IN) :: filename
  !! file to delete

  INTEGER :: unitno

  OPEN (NEWUNIT=unitno, FILE=filename, STATUS="old", ACTION="read")
  CLOSE (unitno, STATUS="delete")
END SUBROUTINE DeleteFile

END PROGRAM main
