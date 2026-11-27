!> author: Shion Shimizu
! date: 2026-11-27
! summary: Consistent tangent against finite differences
!
! Parameters as in `Update_test_1`, for the two yield functions and the
! three elastic laws:
!
! - start from sigma = (-90, -150, -90, 5, 0, 2) with OCR = 1.2.
!   Take four strain increments. They are elastic, plastic, dilative
!   and isotropic. The tangent equals the central finite differences;
! - the elastic tangent of the hyperelastic law is symmetric;
! - from the isotropic NC state, isotropic compression with a small shear:
!   corner return (apex) of OCC, smooth return of MCC.

PROGRAM main
USE AbstractInfinitesimalStrainModel_Class, ONLY: &
  TypeInfinitesimalStrainModelOpt
USE AdditiveCamClayModel_Class, ONLY: AdditiveCamClayModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: p0 = 100.0_DFP
CHARACTER(15), PARAMETER :: ylaws(2) = ["modified       ", &
                                        "original       "], &
                            enames(3) = ["constantPoisson", &
                                         "constantShear  ", &
                                         "hyperelastic   "]
REAL(DFP), PARAMETER :: dirs(6, 4) = RESHAPE( &
                        [-1.0D-4, 0.2D-4, 0.1D-4, 0.3D-4, -0.2D-4, 0.1D-4, &
                         -4.0D-3, 1.0D-3, 0.5D-3, 2.0D-3, -1.0D-3, 0.5D-3, &
                         -2.0D-3, 2.5D-3, 1.5D-3, -3.0D-3, 1.0D-3, 2.0D-3, &
                         -6.0D-3, -6.0D-3, -6.0D-3, 1.0D-5, 0.0D0, 0.0D0], &
                        [6, 4])
INTEGER(I4B) :: ytype, etype

!> committed state of a step, with the tangent and info of the last update
TYPE :: Step_
  REAL(DFP) :: strain0(6)
  REAL(DFP) :: stress0(6)
  REAL(DFP) :: internal0(10)
  REAL(DFP) :: D(6, 6)
  INTEGER(I4B) :: info
END TYPE Step_

CALL e%SetQuietMode(math%yes)

! Test 1: tangents from an anisotropic, lightly overconsolidated state and
! from the isotropic NC state (corner return of OCC)
DO ytype = 1, 2
  DO etype = 1, 3
    CALL CheckTangents(ytype, etype)
    CALL CheckCorner(ytype, etype)
  END DO
END DO

CONTAINS

!> Four increments from sigma = (-90, -150, -90, 5, 0, 2), OCR = 1.2

SUBROUTINE CheckTangents(ytype, etype)
  INTEGER(I4B), INTENT(IN) :: ytype
  INTEGER(I4B), INTENT(IN) :: etype

  TYPE(AdditiveCamClayModel_) :: obj
  TYPE(Step_) :: st
  REAL(DFP) :: err, e1, asym
  INTEGER(I4B) :: icase

  CALL MakeModel(obj, ytype, etype, 1.2_DFP)
  st%stress0 = [-90.0_DFP, -150.0_DFP, -90.0_DFP, 5.0_DFP, math%zero, &
                math%two]
  CALL obj%InitializeInternal(props=obj%GetDefaultProps(), &
                              stress=st%stress0, internal=st%internal0, &
                              info=st%info)
  st%strain0 = math%zero
  st%strain0(1) = 1.0D-3
  ! case 1 is elastic: the tangent of the hyperelastic law is symmetric
  CALL FDTangent(obj, st, st%strain0 + dirs(:, 1), err, asym)
  IF (etype .EQ. 3) THEN
    CALL OK(asym .LT. 1.0D-10, "Update: hyperelastic tangent is "// &
            "symmetric, "//TRIM(ylaws(ytype)))
  END IF
  DO icase = 2, 4
    CALL FDTangent(obj, st, st%strain0 + dirs(:, icase), e1, asym)
    err = MAX(err, MERGE(math%one, e1, st%info .LT. 0))
  END DO
  CALL OK(err .LT. 1.0D-5, "Update: tangent equals FD, "// &
          TRIM(ylaws(ytype))//", "//TRIM(enames(etype)))
END SUBROUTINE CheckTangents

!> Isotropic compression with a small shear from the isotropic NC state

SUBROUTINE CheckCorner(ytype, etype)
  INTEGER(I4B), INTENT(IN) :: ytype
  INTEGER(I4B), INTENT(IN) :: etype

  TYPE(AdditiveCamClayModel_) :: obj
  TYPE(Step_) :: st
  REAL(DFP) :: e1, asym
  LOGICAL(LGT) :: isok

  CALL MakeModel(obj, ytype, etype, math%one)
  st%stress0 = math%zero
  st%stress0(1:3) = -p0
  CALL obj%InitializeInternal(props=obj%GetDefaultProps(), &
                              stress=st%stress0, internal=st%internal0, &
                              info=st%info)
  st%strain0 = math%zero
  CALL FDTangent(obj, st, [-3.0D-3, -3.1D-3, -2.9D-3, 1.0D-5, -2.0D-5, &
                           1.0D-5], e1, asym)
  isok = st%info .GE. 0 .AND. e1 .LT. 1.0D-5
  ! OCC returns to the corner
  IF (ytype .EQ. 2) THEN
    isok = isok .AND. st%info .EQ. TypeInfinitesimalStrainModelOpt%apex
  END IF
  CALL OK(isok, "Update: NC isotropic tangent, "// &
          TRIM(ylaws(ytype))//", "//TRIM(enames(etype)))
END SUBROUTINE CheckCorner

!> Cam clay with the yield function ytype, the elastic law etype and OCR

SUBROUTINE MakeModel(obj, ytype, etype, OCR)
  TYPE(AdditiveCamClayModel_), INTENT(INOUT) :: obj
  INTEGER(I4B), INTENT(IN) :: ytype
  INTEGER(I4B), INTENT(IN) :: etype
  REAL(DFP), INTENT(IN) :: OCR

  CALL obj%SetParam(yieldType=TRIM(ylaws(ytype)), &
                    elasticity=TRIM(enames(etype)), &
                    compressionIndex=0.2_DFP, swellingIndex=0.04_DFP, &
                    M=1.2_DFP, voidRatio=math%one, referencePressure=p0, &
                    poissonRatio=0.3_DFP, shearModulus=3000.0_DFP, &
                    couplingCoefficient=20.0_DFP, OCR=OCR)
END SUBROUTINE MakeModel

!> Stress of the step from st%strain0 to strain; the tangent and info go
! to `st%D` and `st%info`

SUBROUTINE StressAt(obj, st, strain, stress)
  TYPE(AdditiveCamClayModel_), INTENT(IN) :: obj
  TYPE(Step_), INTENT(INOUT) :: st
  REAL(DFP), INTENT(IN) :: strain(6)
  REAL(DFP), INTENT(OUT) :: stress(6)

  REAL(DFP) :: pl0(6), pl(6), q(10)

  pl0 = math%zero
  pl = math%zero
  q = st%internal0
  CALL obj%Update(props=obj%GetDefaultProps(), strain0=st%strain0, &
                  strain=strain, stress0=st%stress0, plasticStrain0=pl0, &
                  internal0=st%internal0, stress=stress, plasticStrain=pl, &
                  internal=q, D=st%D, info=st%info)
END SUBROUTINE StressAt

!> Relative difference of the tangent and central finite differences, and
! the relative asymmetry of the tangent; `st%info` is the info of the step

SUBROUTINE FDTangent(obj, st, strain, err, asym)
  TYPE(AdditiveCamClayModel_), INTENT(IN) :: obj
  TYPE(Step_), INTENT(INOUT) :: st
  REAL(DFP), INTENT(IN) :: strain(6)
  REAL(DFP), INTENT(OUT) :: err
  REAL(DFP), INTENT(OUT) :: asym

  TYPE(Step_) :: fd
  REAL(DFP) :: D(6, 6), Dfd(6, 6), s0(6), sp(6), sm(6), ep(6), em(6), h
  INTEGER(I4B) :: jj

  CALL StressAt(obj, st, strain, s0)
  D = st%D
  fd = st
  h = 1.0D-7 * MAX(MAXVAL(ABS(strain)), 1.0D-6)
  DO jj = 1, 6
    ep = strain
    em = strain
    ep(jj) = ep(jj) + h
    em(jj) = em(jj) - h
    CALL StressAt(obj, fd, ep, sp)
    CALL StressAt(obj, fd, em, sm)
    Dfd(:, jj) = (sp - sm) / (math%two * h)
  END DO
  err = MAXVAL(ABS(D - Dfd)) / MAXVAL(ABS(D))
  asym = MAXVAL(ABS(D - TRANSPOSE(D))) / MAXVAL(ABS(D))
END SUBROUTINE FDTangent
END PROGRAM main
