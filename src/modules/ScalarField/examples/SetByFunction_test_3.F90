!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: SetByFunction on 3D meshes, Lagrange orders 1 to 4
!
! The field u is set by f = (1 + x + 2y - z)**p, with p the order of
! the field. f is in the space of u, so u must be f at the quadrature
! points of each cell. The test computes u there with the global shape
! data of the cell (GetGlobalElemShapeData2).
!
! The test does not use the VTK points. For a tetrahedron or a
! hexahedron of order 3 or more, the base library has no VTK cell type,
! and GetVtkUnstructuredGridData gives no points.
!
! A 3D cell lists its DOFs as vertices, edges, faces and interior. The
! test covers the edge DOFs (from order 2) and the face DOFs (hexahedron
! from order 2, tetrahedron from order 3).
!
! The meshes are a box of two Hexahedron8 cells and a cube of
! Tetrahedron4 cells, both with edges and faces of all orientations.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(12), PARAMETER :: fixtures(2) = ["h1_hex8_box ", "h1_tet4_cube"]
CHARACTER(*), PARAMETER :: h5name = "SetByFunction_test_3.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP

TYPE(FEDomain_), TARGET :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
INTEGER(I4B) :: ifix, order

CALL e%SetQuietMode(math%yes)

DO ifix = 1, SIZE(fixtures)
  CALL ReadMesh(TRIM(fixtures(ifix)))
  CALL geofedof%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                         baseInterpolation="Lagrange", &
                         ipType=ipopt%Equidistance)
  DO order = 1, 4
    CALL CheckOrder(TRIM(fixtures(ifix))//" Lagrange "// &
                    ToString(order)//": u = f at the quadrature points")
  END DO
  CALL geofedof%DEALLOCATE()
  CALL dom%DEALLOCATE()
END DO

CONTAINS

!----------------------------------------------------------------------------
!                                                                    ReadMesh
!----------------------------------------------------------------------------

SUBROUTINE ReadMesh(fixture)
  CHARACTER(*), INTENT(IN) :: fixture
  TYPE(HDF5File_) :: meshfile
  TYPE(MSHFile_) :: mshfile

  CALL mshfile%Initiate(filename="./fixtures/"//fixture//".msh.txt", &
                        STATUS="OLD", ACTION="READ")
  CALL mshfile%OPEN()
  CALL mshfile%READ()
  CALL meshfile%Initiate(filename=h5name, mode="NEW")
  CALL meshfile%SetOverwriteStat(.TRUE.)
  CALL meshfile%OPEN()
  CALL mshfile%Export(hdf5=meshfile, group="")
  CALL mshfile%DEALLOCATE()
  CALL dom%Initiate(meshfile, "")
  CALL meshfile%DEALLOCATE()
END SUBROUTINE ReadMesh

!----------------------------------------------------------------------------
!                                                                  CheckOrder
!----------------------------------------------------------------------------

SUBROUTINE CheckOrder(msg)
  CHARACTER(*), INTENT(IN) :: msg
  TYPE(ScalarField_) :: u
  TYPE(UserFunction_) :: func
  PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr

  CALL fedof%Initiate(order=order, dom=dom, baseContinuity="H1", &
                      baseInterpolation="Lagrange", &
                      ipType=ipopt%Equidistance)
  CALL u%Initiate(NAME="u", engine="NATIVE_SERIAL", fedof=fedof, &
                  geofedof=geofedof)

  CALL func%Initiate(name="f", returnType=fevaropt%scalar, &
                     argType=fevaropt%space, numArgs=4_I4B, &
                     numReturns=1_I4B)
  funcptr => ScalarFunc
  CALL func%SetScalarFunctionPointer(funcptr)

  CALL u%Set(VALUE=0.0_DFP)
  CALL u%SetByFunction(func=func)

  CALL OK(QuadratureError(u) .LT. tol, msg)

  CALL func%DEALLOCATE()
  CALL u%DEALLOCATE()
  CALL fedof%DEALLOCATE()
END SUBROUTINE CheckOrder

!----------------------------------------------------------------------------
!                                                             QuadratureError
!----------------------------------------------------------------------------

! Largest error |u - f| at the quadrature points of all cells
FUNCTION QuadratureError(u) RESULT(err)
  TYPE(ScalarField_), INTENT(INOUT) :: u
  REAL(DFP) :: err

  CLASS(AbstractMesh_), POINTER :: mesh
  CLASS(AbstractFE_), POINTER :: feptr, geofeptr
  TYPE(ElemShapeData_) :: elemsd, geoElemsd
  TYPE(QuadraturePoint_) :: quad
  REAL(DFP) :: xij(3, 8), args(4), fx, nodalValue(200)
  INTEGER(I4B) :: con(200), tcon, iel, ips, nrow, ncol, nv

  err = 0.0_DFP
  args = 0.0_DFP
  mesh => dom%GetMeshPointer()

  DO iel = 1, mesh%GetTotalElements()
    CALL fedof%SetFE(globalElement=iel, islocal=math%yes)
    feptr => fedof%GetFEPointer(globalElement=iel, islocal=math%yes)
    CALL geofedof%SetFE(globalElement=iel, islocal=math%yes)
    geofeptr => geofedof%GetFEPointer(globalElement=iel, islocal=math%yes)
    CALL mesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                           globalElement=iel, islocal=math%yes)
    CALL feptr%GetGlobalElemShapeData2( &
      geofeptr=geofeptr, elemsd=elemsd, geoelemsd=geoElemsd, &
      xij=xij(1:nrow, 1:ncol), quad=quad)
    CALL fedof%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                                opt="A", ans=con, tsize=tcon)
    CALL u%Get(VALUE=nodalValue, globalNode=con(1:tcon), &
               islocal=math%yes, tsize=nv)
    DO ips = 1, elemsd%nips
      args(1:3) = elemsd%coord(1:3, ips)
      CALL ScalarFunc(args, 4_I4B, fx)
      err = MAX(err, ABS(fx - DOT_PRODUCT(nodalValue(1:nv), &
                                          elemsd%N(1:nv, ips))))
    END DO
  END DO

  NULLIFY (mesh, feptr, geofeptr)
END FUNCTION QuadratureError

!----------------------------------------------------------------------------
!                                                                  ScalarFunc
!----------------------------------------------------------------------------

! A polynomial of the cell order, so the space of u holds it
SUBROUTINE ScalarFunc(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans

  ans = (1.0_DFP + args(1) + 2.0_DFP * args(2) - args(3))**order
END SUBROUTINE ScalarFunc

END PROGRAM main
