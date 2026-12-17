!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: H1 Lagrange FEDOF on a tetrahedron mesh
!
! The fixture h1_tet4_cube.msh.txt is a unit cube cut into six
! Tetrahedron4 elements: 8 nodes, 19 edges, 18 faces and 6 cells.
! For order p an edge has p - 1 DOFs, a face (p - 1)(p - 2) / 2 and a
! cell (p - 1)(p - 2)(p - 3) / 6. An element has
! (p + 1)(p + 2)(p + 3) / 6.
!
! Run from this examples directory. The test writes the mesh to
! H1TetLagrange_test_1.h5 and deletes it at the end.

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
USE MSHFile_Class, ONLY: MSHFile_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5name = "H1TetLagrange_test_1.h5"
TYPE(MSHFile_) :: msh
TYPE(FEDOF_) :: obj
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile
CLASS(AbstractMesh_), POINTER :: meshptr
INTEGER(I4B) :: ent(4), p, want, iel, tsize, con(64), unitno
CHARACTER(:), ALLOCATABLE :: msg
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)

CALL msh%Initiate(filename="./fixtures/h1_tet4_cube.msh.txt", &
                  status="OLD", action="READ")
CALL msh%OPEN()
CALL msh%READ()
CALL meshfile%Initiate(filename=h5name, mode="NEW")
CALL meshfile%SetOverwriteStat(.TRUE.)
CALL meshfile%OPEN()
CALL msh%Export(hdf5=meshfile, group="")
CALL msh%DEALLOCATE()
CALL dom%Initiate(meshfile, "")
meshptr => dom%GetMeshPointer()

DO p = 1, 3
  msg = "order "//ToString(p)//": "
  CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                    ipType=TypeInterpolationOpt%Equidistance, order=p, &
                    dom=dom)
  ent = meshptr%GetTotalEntities()
  IF (p .EQ. 1) CALL OK(ALL(ent .EQ. [8, 19, 18, 6]), "mesh entities")

  want = 8 + 19 * (p - 1) + 18 * (p - 1) * (p - 2) / 2 &
         + 6 * (p - 1) * (p - 2) * (p - 3) / 6
  CALL OK(obj%GetTotalDOF() .EQ. want, msg//"total DOF")

  isok = .TRUE.
  DO iel = 1, 6
    CALL obj%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                              ans=con, tsize=tsize, opt="A")
    isok = isok .AND. tsize .EQ. (p + 1) * (p + 2) * (p + 3) / 6
    isok = isok .AND. ALL(con(1:tsize) .GE. 1) .AND. &
           ALL(con(1:tsize) .LE. want)
  END DO
  CALL OK(isok, msg//"element connectivity")
END DO

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
OPEN (NEWUNIT=unitno, FILE=h5name, STATUS="OLD", ACTION="READ")
CLOSE (unitno, STATUS="DELETE")
END PROGRAM main
