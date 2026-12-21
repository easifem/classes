!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: H1 Lagrange FEDOF on a hexahedron mesh
!
! The mesh small_hexa8_mesh.h5 has two Hexahedron8 elements which share
! one face: 12 nodes, 20 edges, 11 faces and 2 cells. For order p an edge
! has p - 1 DOFs, a face (p - 1)**2 and a cell (p - 1)**3. An element has
! (p + 1)**3.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_hexa8_mesh.h5"
TYPE(FEDOF_) :: obj
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile
CLASS(AbstractMesh_), POINTER :: meshptr
INTEGER(I4B) :: ent(4), p, want, iel, tsize, con(64)
CHARACTER(:), ALLOCATABLE :: msg
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
meshptr => dom%GetMeshPointer()

DO p = 1, 3
  msg = "order "//ToString(p)//": "
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    ipType=TypeInterpolationOpt%Equidistance, order=p, &
                    dom=dom)
  ent = meshptr%GetTotalEntities()
  IF (p .EQ. 1) CALL OK(ALL(ent .EQ. [12, 20, 11, 2]), "mesh entities")

  want = 12 + 20 * (p - 1) + 11 * (p - 1)**2 + 2 * (p - 1)**3
  CALL OK(obj%GetTotalDOF() .EQ. want, msg//"total DOF")

  isok = .TRUE.
  DO iel = 1, 2
    CALL obj%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                              ans=con, tsize=tsize, opt="A")
    isok = isok .AND. tsize .EQ. (p + 1)**3
    isok = isok .AND. ALL(con(1:tsize) .GE. 1) .AND. &
           ALL(con(1:tsize) .LE. want)
  END DO
  CALL OK(isok, msg//"element connectivity")
END DO

meshptr => NULL()
CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
