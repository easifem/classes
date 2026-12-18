!> author: Shion Shimizu
! date: 2026-12-18
! summary: Initiate a vector mesh field from a user function
!
! STVectorMeshFieldInitiate4 initiates a mesh field that matches a user
! function.
! It reads the return type, the argument type and the size of the
! values from the function; nns is the largest number of nodes of an
! element of the mesh. Initiate only allocates the data, so the test
! checks the rank of the shape (GetTotalShape) and nns (GetMaxNNE).
!
! - A space-time function gives a normal field with varType space-time and
!   the shape [nsd, nns, nnt] in each element.
! - A constant function gives a constant field with the shape
!   [nsd].

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE MeshField_Class, ONLY: STVectorMeshFieldInitiate4
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2, nnt = 2

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
INTEGER(I4B) :: nns

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)
nns = amesh%GetMaxNNE()

! Test 1: a space-time function
BLOCK
  TYPE(MeshField_) :: obj
  TYPE(UserFunction_) :: func

  CALL func%Initiate(name="f", returnType=fevaropt%vector, &
                     argType=fevaropt%spaceTime, numArgs=nsd + 1, &
                     numReturns=nsd)
  CALL STVectorMeshFieldInitiate4( &
    obj=obj, mesh=amesh, func=func, name="f", &
    engine=engineopt%native_serial, nnt=nnt)

  CALL OK(obj%GetRank() .EQ. fevaropt%vector, "space-time: GetRank")
  CALL OK(obj%GetVarType() .EQ. fevaropt%spaceTime, "space-time: GetVarType")
  CALL OK(obj%GetDefineOn() .EQ. fevaropt%nodal, &
          "space-time: GetDefineOn")
  CALL OK(obj%GetTotalShape() .EQ. SIZE([nsd, nns, nnt]), &
          "space-time: GetTotalShape")
  CALL OK(obj%GetMaxNNE() .EQ. nns, "space-time: GetMaxNNE")

  CALL obj%DEALLOCATE()
  CALL func%DEALLOCATE()
END BLOCK

! Test 2: a constant function
BLOCK
  TYPE(MeshField_) :: obj
  TYPE(UserFunction_) :: func

  CALL func%Initiate(name="c", returnType=fevaropt%vector, &
                     argType=fevaropt%constant, &
                     numReturns=nsd)
  CALL STVectorMeshFieldInitiate4( &
    obj=obj, mesh=amesh, func=func, name="c", &
    engine=engineopt%native_serial, nnt=nnt)

  CALL OK(obj%GetVarType() .EQ. fevaropt%constant, "constant: GetVarType")
  CALL OK(obj%GetTotalShape() .EQ. SIZE([nsd]), &
          "constant: GetTotalShape")
  CALL OK(obj%GetMaxNNE() .EQ. 1, "constant: GetMaxNNE")

  CALL obj%DEALLOCATE()
  CALL func%DEALLOCATE()
END BLOCK

CALL amesh%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
