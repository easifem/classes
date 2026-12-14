!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Insert and Set one element of a mesh field by a user function
!
! Insert(func, globalElement, islocal) evaluates func at the nodes of
! one element and inserts the values. Set(func, globalElement, islocal)
! updates one element in the same way. Set(func) updates all elements.
!
! Here func1 = x + y and func2 = 2 (x + y).

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: math => TypeMathOpt
USE EngineOpt_Class, ONLY: engineopt => TypeEngineOpt
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE FieldOpt_Class, ONLY: fieldopt => TypeFieldOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshField_Class, ONLY: MeshField_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_tri3_mesh.h5"
INTEGER(I4B), PARAMETER :: nsd = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(HDF5File_) :: meshfile
TYPE(FEMesh_) :: amesh
TYPE(MeshField_) :: obj
TYPE(UserFunction_) :: func1, func2
PROCEDURE(InterfaceScalarSubroutine), POINTER :: fptr => NULL()
INTEGER(I4B) :: telements, nns
REAL(DFP), ALLOCATABLE :: xij(:, :), found(:)

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(fileName=filename, MODE="READ")
CALL meshfile%OPEN()
CALL amesh%Initiate(hdf5=meshfile, dim=nsd)

nns = amesh%GetMaxNNE()
telements = amesh%GetTotalElements()
ALLOCATE (xij(3, nns), found(nns))
xij = 0.0_DFP

CALL func1%Initiate(name="func1", returnType=fevaropt%scalar, &
                    argType=fevaropt%space, numArgs=nsd)
fptr => SumXY
CALL func1%SetScalarFunctionPointer(func=fptr)

CALL func2%Initiate(name="func2", returnType=fevaropt%scalar, &
                    argType=fevaropt%space, numArgs=nsd)
fptr => TwiceSumXY
CALL func2%SetScalarFunctionPointer(func=fptr)

CALL obj%Initiate( &
  name="scalarMeshField", fieldType=fieldopt%normal, &
  engine=engineopt%native_serial, defineOn=fevaropt%nodal, &
  varType=fevaropt%space, rank=fevaropt%scalar, s=[nns], mesh=amesh)

! Test 1: Insert element by element by func1
BLOCK
  INTEGER(I4B) :: iel
  DO iel = 1, telements
    CALL obj%Insert(func=func1, globalElement=iel, islocal=math%yes)
  END DO
  CALL OK(Check(1.0_DFP, 1.0_DFP), "Insert(func, globalElement)")
END BLOCK

! Test 2: Set element 1 by func2
BLOCK
  CALL obj%Set(func=func2, globalElement=1, islocal=math%yes)
  CALL OK(Check(2.0_DFP, 1.0_DFP), "Set(func, globalElement)")
END BLOCK

! Test 3: Set all the elements by func2
BLOCK
  CALL obj%Set(func=func2)
  CALL OK(Check(2.0_DFP, 2.0_DFP), "Set(func)")
END BLOCK

CALL obj%DEALLOCATE()
CALL func1%DEALLOCATE()
CALL func2%DEALLOCATE()
CALL amesh%DEALLOCATE()
CALL meshfile%CLOSE()
CALL meshfile%DEALLOCATE()

CONTAINS

SUBROUTINE SumXY(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = args(1) + args(2)
END SUBROUTINE SumXY

SUBROUTINE TwiceSumXY(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  ans = 2.0_DFP * (args(1) + args(2))
END SUBROUTINE TwiceSumXY

! Element 1 should contain first*(x+y), the others rest*(x+y)
FUNCTION Check(first, rest) RESULT(ans)
  REAL(DFP), INTENT(IN) :: first, rest
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: iel, nrow, ncol, tsize
  REAL(DFP) :: scale

  ans = .TRUE.
  DO iel = 1, telements
    scale = rest
    IF (iel .EQ. 1) scale = first
    CALL amesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                            globalElement=iel, islocal=math%yes)
    CALL obj%GetSpaceScalarField_(globalElement=iel, ans=found, &
                                  tsize=tsize, islocal=math%yes)
    ans = ans .AND. (tsize .EQ. ncol)
    ans = ans .AND. ALL(ABS(found(1:tsize) - scale * &
                            (xij(1, 1:ncol) + xij(2, 1:ncol))) .LT. tol)
  END DO
END FUNCTION Check

END PROGRAM main
