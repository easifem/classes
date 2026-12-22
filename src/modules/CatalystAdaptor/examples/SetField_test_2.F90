!> author: Shion Shimizu
! date: 2026-12-22
! summary: SetField with a used name and another component count
!
! The adaptor starts with the Catalyst stub implementation (see
! SetField_test_2.toml), so it needs no ParaView and does not read the
! script. The mesh two_quads_a has two Quadrangle4 elements and six
! nodes. The fields u (two space components) and p have order 1.
!
! SetField(name="u", field=u) with a vector field adds the field u with
! three components. SetField(name="u", field=p) with a scalar field then
! uses the same name with one component. This raises an error in a
! debug build, and u keeps its three components.
!
! Needs easifemClasses built with USE_CATALYST.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeQuadratureOpt
USE CatalystAdaptor_Class, ONLY: CatalystAdaptor_
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFile = "./SetField_test_2.toml"
CHARACTER(*), PARAMETER :: h5Name = "./SetField_test_2.h5"
TYPE(CatalystAdaptor_) :: obj
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: u
TYPE(ScalarField_) :: p
TYPE(toml_table), ALLOCATABLE :: table
CLASS(AbstractMesh_), POINTER :: mesh
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! domain and fields
CALL MakeDomain("./meshdata/two_quads_a.msh.txt", h5Name, meshfile, dom)
CALL fedof%Initiate(order=1, dom=dom, baseContinuity="H1", &
                    baseInterpolation="Lagrange", &
                    ipType=TypeQuadratureOpt%equidistance)
CALL geofedof%Initiate(order=1, dom=dom, baseContinuity="H1", &
                       baseInterpolation="Lagrange", &
                       ipType=TypeQuadratureOpt%equidistance)
CALL u%Initiate(name="u", engine="NATIVE_SERIAL", fedof=fedof, &
                geofedof=geofedof, spaceCompo=2)
CALL p%Initiate(name="p", engine="NATIVE_SERIAL", fedof=fedof, &
                geofedof=geofedof)
CALL u%Set(VALUE=1.0_DFP)
CALL p%Set(VALUE=2.0_DFP)

! adaptor with the Catalyst stub
CALL GetValue(table=table, filename=tomlFile)
CALL obj%ImportFromToml(table=table)
mesh => fedof%GetMeshPointer()
CALL obj%Initiate(mesh=mesh)
NULLIFY (mesh)

! Test 1: Catalyst starts
CALL OK(obj%isInit, "Initiate: isInit")
CALL OK(obj%nPoints .EQ. 6, "Initiate: six points")

! Test 2: the vector field adds u with three components
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%SetField(name="u", field=u)
CALL OK(obj%nFields .EQ. 1, "SetField (vector): one field")
CALL OK(obj%fieldNComp(1) .EQ. 3, "SetField (vector): three components")
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, &
        "SetField (vector): no error")

! Test 3: the scalar field with the same name; u keeps three components
CALL obj%SetField(name="u", field=p)
CALL OK(obj%nFields .EQ. 1, "SetField (scalar): still one field")
CALL OK(obj%fieldNComp(1) .EQ. 3, &
        "SetField (scalar): u keeps three components")

#ifdef DEBUG_VER
! Test 4: the other component count is an error in a debug build
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
        "SetField (scalar): debug error")
#endif

CALL e%SetStopOnError(math%yes)
CALL obj%DEALLOCATE()
CALL u%DEALLOCATE()
CALL p%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%Delete()
CALL meshfile%DEALLOCATE()

CONTAINS

! Read a Gmsh text mesh, write it to an HDF5 file and read the domain.

SUBROUTINE MakeDomain(mshName, outName, outFile, outDom)
  CHARACTER(*), INTENT(IN) :: mshName
  !! Gmsh mesh file to read
  CHARACTER(*), INTENT(IN) :: outName
  !! HDF5 file to write
  TYPE(HDF5File_), INTENT(INOUT) :: outFile
  !! HDF5 mesh file
  TYPE(FEDomain_), INTENT(INOUT) :: outDom
  !! domain read from outFile

  TYPE(MSHFile_) :: source

  CALL source%Initiate(filename=mshName, STATUS="OLD", ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL outFile%Initiate(filename=outName, mode="NEW")
  CALL outFile%SetOverwriteStat(math%yes)
  CALL outFile%OPEN()
  CALL source%Export(hdf5=outFile, group="")
  CALL source%DEALLOCATE()
  CALL outDom%Initiate(outFile, "")
END SUBROUTINE MakeDomain

END PROGRAM main
