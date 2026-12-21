!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Node coordinates of a mesh with gaps in the node numbers
!
! The mesh two_quads_sparse has two Quadrangle4 elements on
! [0, 2] x [0, 1] with the global node numbers 2, 4, 6, 8, 10 and 12. The
! vector field x has three space components.
!
! VectorFieldSetNodeCoord sets x at each local node to the coordinates of
! that node. The third component of x must be zero.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE FieldUtility, ONLY: VectorFieldSetNodeCoord
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5Name = "VectorFieldSetNodeCoord_test_2.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: x
CLASS(AbstractMesh_), POINTER :: mesh
REAL(DFP) :: xij(3), val(3)
INTEGER(I4B) :: ii, tsize, vsize
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)
CALL MakeDomain("./meshdata/two_quads_sparse.msh.txt", h5Name, &
                meshfile, dom)
CALL fedof%Initiate(order=1, dom=dom, baseContinuity="H1", &
                    baseInterpolation="Lagrange", &
                    ipType=TypeQuadratureOpt%equidistance)
CALL geofedof%Initiate(order=1, dom=dom, baseContinuity="H1", &
                       baseInterpolation="Lagrange", &
                       ipType=TypeQuadratureOpt%equidistance)
CALL x%Initiate(name="x", engine="NATIVE_SERIAL", fedof=fedof, &
                geofedof=geofedof, spaceCompo=3)
mesh => fedof%GetMeshPointer()

CALL x%Set(VALUE=-1.0_DFP)
CALL VectorFieldSetNodeCoord(obj=x, mesh=mesh)

! Test 1: the values are the coordinates of the nodes
CALL OK(mesh%GetTotalNodes() .EQ. 6, "six nodes")
isok = .TRUE.
DO ii = 1, 6
  CALL mesh%GetNodeCoord(globalNode=ii, islocal=math%yes, &
                         nodeCoord=xij, tsize=tsize)
  CALL x%Get(VALUE=val, tsize=vsize, globalNode=ii)
  isok = isok .AND. (vsize .EQ. 3)
  isok = isok .AND. ALL(ABS(val(1:2) - xij(1:2)) .LT. tol)
END DO
CALL OK(isok, "x(node) = node coordinates")

! Test 2: the third component is zero
isok = .TRUE.
DO ii = 1, 6
  CALL x%Get(VALUE=val, tsize=vsize, globalNode=ii)
  isok = isok .AND. (ABS(val(3)) .LT. tol)
END DO
CALL OK(isok, "z = 0")

NULLIFY (mesh)
CALL x%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
CALL DeleteFile(h5Name)

CONTAINS

! Read a Gmsh text mesh, write it to an HDF5 file and read the domain.

SUBROUTINE MakeDomain(mshName, h5Name, meshfile, dom)
  CHARACTER(*), INTENT(IN) :: mshName
  !! Gmsh mesh file to read
  CHARACTER(*), INTENT(IN) :: h5Name
  !! HDF5 file to write
  TYPE(HDF5File_), INTENT(INOUT) :: meshfile
  !! HDF5 mesh file
  TYPE(FEDomain_), INTENT(INOUT) :: dom
  !! domain read from meshfile

  TYPE(MSHFile_) :: source

  CALL source%Initiate(filename=mshName, STATUS="OLD", ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL meshfile%Initiate(filename=h5Name, mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL source%Export(hdf5=meshfile, group="")
  CALL source%DEALLOCATE()
  CALL dom%Initiate(meshfile, "")
END SUBROUTINE MakeDomain

SUBROUTINE DeleteFile(filename)
  CHARACTER(*), INTENT(IN) :: filename
  !! file to delete

  INTEGER(I4B) :: unitno

  OPEN (NEWUNIT=unitno, FILE=filename, STATUS="old", ACTION="read")
  CLOSE (unitno, STATUS="delete")
END SUBROUTINE DeleteFile

END PROGRAM main
