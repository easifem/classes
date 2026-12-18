!> author: Shion Shimizu
! date: 2026-12-18
! summary: Export a material to HDF5 and import it back
!
! AbstractMaterial_ is abstract. The test uses an empty child type.
! The program creates Import_test_1.h5 in the working directory.
!
! The material "steel" is read from AbstractMaterial.toml. It has the
! properties youngsModulus (200) and rho (7850). Export writes
!
! - group/name,
! - group/StringR1/propNames,
! - group/UserFunctionR0/<property name> for each property.
!
! Import reads them into a new material. The tests check the layout,
! the name, the property names and the values. A material without
! properties exports only its name.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE AbstractMaterial_Class, ONLY: AbstractMaterialInitiate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

CHARACTER(*), PARAMETER :: filename = "./Import_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(HDF5File_) :: hdf5file

CALL e%SetQuietMode(math%yes)

! write the file
BLOCK
  TYPE(TestMaterial_) :: source, empty
  CALL source%ImportFromToml(tomlName="material", &
                             filename="./AbstractMaterial.toml")
  CALL AbstractMaterialInitiate(obj=empty, name="empty")
  CALL hdf5file%Initiate(filename=filename, mode="NEW")
  CALL hdf5file%OPEN()
  CALL source%Export(hdf5file, "/material")
  CALL empty%Export(hdf5file, "/empty")
  CALL hdf5file%DEALLOCATE()
  CALL source%DEALLOCATE()
  CALL empty%DEALLOCATE()
END BLOCK

CALL hdf5file%Initiate(filename=filename, mode="READ")
CALL hdf5file%OPEN()

! Test 1: layout of the file
CALL OK(hdf5file%PathExists("/material/name"), "Export: name")
CALL OK(hdf5file%PathExists("/material/StringR1/propNames"), &
        "Export: propNames")
CALL OK(hdf5file%PathExists("/material/UserFunctionR0/youngsModulus"), &
        "Export: youngsModulus")
CALL OK(hdf5file%PathExists("/material/UserFunctionR0/rho"), &
        "Export: rho")
CALL OK(.NOT. hdf5file%PathExists("/empty/StringR1"), &
        "Export: no propNames without properties")

! Test 2: import the material
BLOCK
  TYPE(TestMaterial_) :: obj
  TYPE(UserFunction_), POINTER :: ptr
  REAL(DFP) :: val

  CALL obj%IMPORT(hdf5file, "/material")
  CALL OK(obj%GetName() .EQ. "steel", "Import: name")
  CALL OK(obj%IsMaterialPresent("youngsModulus"), &
          "Import: youngsModulus present")
  CALL OK(obj%IsMaterialPresent("rho"), "Import: rho present")
  CALL OK(.NOT. obj%IsMaterialPresent("density"), &
          "Import: density not present")

  IF (obj%IsMaterialPresent("youngsModulus")) THEN
    ptr => obj%GetMaterialPointer("youngsModulus")
    CALL ptr%Get(val=val)
    CALL OK(ABS(val - 200.0_DFP) .LT. tol, "Import: youngsModulus value")
  END IF

  IF (obj%IsMaterialPresent("rho")) THEN
    ptr => obj%GetMaterialPointer("rho")
    CALL ptr%Get(val=val)
    CALL OK(ABS(val - 7850.0_DFP) .LT. tol, "Import: rho value")
  END IF

  ptr => NULL()
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: import a material without properties
BLOCK
  TYPE(TestMaterial_) :: obj
  CALL obj%IMPORT(hdf5file, "/empty")
  CALL OK(obj%GetName() .EQ. "empty", "Import: name without properties")
  CALL OK(.NOT. obj%IsMaterialPresent("rho"), &
          "Import: no properties")
  CALL obj%DEALLOCATE()
END BLOCK

CALL hdf5file%DEALLOCATE()
END PROGRAM main
