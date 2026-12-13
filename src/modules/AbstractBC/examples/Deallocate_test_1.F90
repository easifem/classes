!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a boundary condition
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
! The boundary is line 1 of square_3x2.h5 (the bottom edge).
!
! The tests check that after Deallocate:
!
! - the object is not initiated,
! - idof is 0 and nodalValueType is -1,
! - the element-to-face and element-to-edge data are cleared,
! - the user function is cleared. The object owns the function that
!   is given to SetUserFunction, so the function must be allocated
!   with ALLOCATE; Deallocate frees it.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: meshFileName = "./meshdata/square_3x2.h5"
TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile
TYPE(MeshSelection_) :: boundary
TYPE(DirichletBC_) :: obj

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=meshFileName, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=1, meshID=[1])
CALL boundary%Set()

! Test 1: constant condition with element-to-face data
BLOCK
  INTEGER(I4B) :: nodalValueType

  CALL obj%Initiate(boundary=boundary, dom=dom, idof=1_I4B, &
                    nodalValueType=fevaropt%constant)
  CALL obj%Set(constantNodalValue=1.0_DFP)
  CALL obj%SetElemToLocalBoundary()
  CALL obj%DEALLOCATE()

  CALL obj%GetParam(nodalValueType=nodalValueType)
  CALL OK(.NOT. obj%IsInitiated(), "Deallocate: IsInitiated is false")
  CALL OK(obj%GetDOFNo() .EQ. 0, "Deallocate: idof is 0")
  CALL OK(nodalValueType .EQ. -1, "Deallocate: nodalValueType is -1")
  CALL OK(.NOT. obj%IsElemToFaceInitiated(), &
          "Deallocate: IsElemToFaceInitiated is false")
  CALL OK(.NOT. obj%IsElemToEdgeInitiated(), &
          "Deallocate: IsElemToEdgeInitiated is false")
  CALL OK(obj%GetTotalElemToFace() .EQ. 0, &
          "Deallocate: GetTotalElemToFace is 0")
  CALL OK(obj%GetTotalElemToEdge() .EQ. 0, &
          "Deallocate: GetTotalElemToEdge is 0")
END BLOCK

! Test 2: Deallocate frees the user function
BLOCK
  TYPE(UserFunction_), POINTER :: func

  CALL obj%Initiate(boundary=boundary, dom=dom, isUserFunction=math%yes, &
                    nodalValueType=fevaropt%space)
  ALLOCATE (func)
  CALL func%Initiate(name="g", returnType=fevaropt%scalar, &
                     argType=fevaropt%space, numArgs=4_I4B, &
                     numReturns=1_I4B)
  CALL obj%SetUserFunction(func)
  ! obj owns func now; do not deallocate it here
  func => NULL()

  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsUseFunction(), "Deallocate: IsUseFunction is false")
END BLOCK

! Test 3: Deallocate of an object that is not initiated does nothing
BLOCK
  TYPE(DirichletBC_) :: obj2
  CALL obj2%DEALLOCATE()
  CALL OK(.NOT. obj2%IsInitiated(), "Deallocate: new object")
END BLOCK

CALL boundary%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
