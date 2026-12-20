!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a domain from a toml file
!
! The table [domain] of ImportFromToml_test_1.toml gives the mesh file
! and the number of media (totalMedium = 2). ImportFromToml opens the
! mesh file, imports the domain and sets the number of media of the
! elements of dimension 1 to nsd.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with nine
! nodes, four Quadrangle4 elements (13 to 16) and eight Line2
! elements (5 to 12).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FEDomain_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL obj%ImportFromToml(tomlName="domain", &
                        filename="ImportFromToml_test_1.toml")

! Test 1: the domain is read from the mesh file
BLOCK
  CALL OK(obj%IsInitiated(), "IsInitiated")
  CALL OK(obj%GetTotalNodes() .EQ. 9_I4B, "GetTotalNodes")
  CALL OK(obj%GetTotalElements() .EQ. 4_I4B, "GetTotalElements")
END BLOCK

! Test 2: totalMedium is set for the meshes of dimension 1 and 2
BLOCK
  CALL OK(obj%GetTotalMaterial(dim=2_I4B, globalElement=13_I4B) &
          .EQ. 2_I4B, "totalMedium of the surface mesh")
  CALL OK(obj%GetTotalMaterial(dim=1_I4B, globalElement=5_I4B) &
          .EQ. 2_I4B, "totalMedium of the curve mesh")
END BLOCK

! Test 3: import again into the same domain, and print the table
BLOCK
  CALL obj%ImportFromToml(tomlName="domain", &
                          filename="ImportFromToml_test_1.toml", &
                          printToml=math%yes)
  CALL OK(obj%IsInitiated(), "import again: IsInitiated")
  CALL OK(obj%GetTotalNodes() .EQ. 9_I4B, "import again: GetTotalNodes")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
