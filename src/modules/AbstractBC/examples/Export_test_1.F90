!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export a boundary condition to HDF5 and import it back
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
! The boundary is lines 1 and 2 of square_3x2.h5 (bottom and right
! edges).
!
! A constant condition with idof = 2 and value 3.5 is exported to the
! group "/bc" of Export_test_1.h5. Import reads it into a second object.
!
! The tests check that the imported object:
!
! - is initiated,
! - has the same idof, nodal value type and constant value,
! - has no user function,
! - has the same boundary mesh ids.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: meshFileName = "./meshdata/square_3x2.h5"
CHARACTER(*), PARAMETER :: filename = "./Export_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile, h5
TYPE(MeshSelection_) :: boundary
TYPE(DirichletBC_) :: obj, obj2

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=meshFileName, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=1, meshID=[1, 2])
CALL boundary%Set()

CALL obj%Initiate(boundary=boundary, dom=dom, name="bottomRight", &
                  idof=2_I4B, nodalValueType=fevaropt%constant)
CALL obj%Set(constantNodalValue=3.5_DFP)

! Export
CALL h5%Initiate(filename=filename, mode="NEW")
CALL h5%OPEN()
CALL obj%Export(hdf5=h5, group="/bc")
CALL h5%DEALLOCATE()

! Import
CALL h5%Initiate(filename=filename, mode="READ")
CALL h5%OPEN()
CALL obj2%IMPORT(hdf5=h5, group="/bc", dom=dom)
CALL h5%DEALLOCATE()

! Test 1: the imported object is initiated
BLOCK
  CALL OK(obj2%IsInitiated(), "Import: IsInitiated")
END BLOCK

! Test 2: idof, nodal value type and value
BLOCK
  INTEGER(I4B) :: nodalValueType

  CALL obj2%GetParam(nodalValueType=nodalValueType)
  CALL OK(obj2%GetDOFNo() .EQ. 2, "Import: idof")
  CALL OK(nodalValueType .EQ. fevaropt%constant, "Import: nodalValueType")
  CALL OK(ABS(obj2%GetConstantNodalValue() - 3.5_DFP) .LT. tol, &
          "Import: constant value")
END BLOCK

! Test 3: no user function
BLOCK
  LOGICAL(LGT) :: isUseExternal
  CALL obj2%GetParam(isUseExternal=isUseExternal)
  CALL OK(.NOT. (obj2%IsUseFunction() .OR. isUseExternal), &
          "Import: no user function, not external")
END BLOCK

! Test 4: boundary mesh ids
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ids(:)
  ids = obj2%GetMeshID(dim=1_I4B)
  CALL OK(SIZE(ids) .EQ. 2, "Import: number of line mesh ids")
  IF (SIZE(ids) .EQ. 2) THEN
    CALL OK(ALL(ids .EQ. [1, 2]), "Import: line mesh ids")
  END IF
END BLOCK

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
CALL boundary%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
