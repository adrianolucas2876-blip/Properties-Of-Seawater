PROGRAM OceanProperties
  IMPLICIT NONE
  ! Deklarasi variabel umum
  REAL :: S, T, P, PR
  REAL :: ATG_val, THETA, U

  PRINT *, 'Masukkan Salinitas (PSU): '
  READ *, S
  PRINT *, 'Masukkan Temperatur in-situ (C): '
  READ *, T
  PRINT *, 'Masukkan Tekanan in-situ (dbar): '
  READ *, P
  PRINT *, 'Masukkan Tekanan referensi (dbar): '
  READ *, PR

  ATG_val = ATG(S, T, P)
  PRINT *, 'Adiabatic Temperature Gradient (ATG) = ', ATG_val, ' C/dbar'

  THETA = Potential_Temperature(S, T, P, PR)
  PRINT *, 'Temperatur potensial (theta) pada PR = ', THETA, ' C'

  U = SoundSpeed(S, T, P)
  PRINT *, 'Kecepatan suara dalam air laut = ', U, ' m/s'

CONTAINS

  REAL FUNCTION ATG(S, T, P)
    IMPLICIT NONE
    REAL, INTENT(IN) :: S, T, P
    REAL :: lapse_rate

    lapse_rate = 3.5803E-5 + 8.5258E-6*T - 6.8360E-8*T**2 + 6.6228E-10*T**3 &
         + (1.8932E-6 - 4.2393E-8*T)*(S - 35.0) &
         + (1.8741E-8 - 6.7795E-10*T + 8.7330E-12*T**2 - 5.4481E-14*T**3 &
            + (-1.1351E-10 + 2.7759E-12*T)*(S - 35.0))*P &
         + (-4.6206E-13 + 1.8676E-14*T - 2.1687E-16*T**2)*P**2

    ATG = lapse_rate
  END FUNCTION ATG

  REAL FUNCTION Potential_Temperature(S, T0, P0, PR)
    IMPLICIT NONE
    REAL, INTENT(IN) :: S, T0, P0, PR
    REAL :: P, T, H, XK, Q

    P = P0
    T = T0
    H = PR - P

    XK = H * ATG(S, T, P)
    T  = T + 0.5 * XK
    Q  = XK

    P  = P + 0.5 * H
    XK = H * ATG(S, T, P)
    T  = T + 0.29289322 * (XK - Q)
    Q  = 0.58578644 * XK + 0.121320344 * Q

    XK = H * ATG(S, T, P)
    T  = T + 1.707106781 * (XK - Q)
    Q  = 3.414213562 * XK - 4.121320344 * Q

    P  = P + 0.5 * H
    XK = H * ATG(S, T, P)

    Potential_Temperature = T + (XK - 2.0 * Q) / 6.0
  END FUNCTION Potential_Temperature

  REAL FUNCTION SoundSpeed(S, T, P)
    IMPLICIT NONE
    REAL, INTENT(IN) :: S, T, P
    REAL :: A, B, D, CW

    CW = (1402.388 + 5.0371*T - 5.80852E-2*T**2 + 3.3420E-4*T**3 - 1.47800E-6*T**4 + 3.1464E-9*T**5) &
       + (0.153563 + 6.8982E-4*T - 8.1788E-6*T**2 + 1.3621E-7*T**3 - 6.1185E-10*T**4)*P &
       + (3.1260E-5 - 1.7107E-6*T + 2.5974E-8*T**2 - 2.5335E-10*T**3 + 1.0405E-12*T**4)*P**2 &
       - (9.7729E-9 - 3.8504E-10*T + 2.3643E-12*T**2)*P**3

    A = (1.389 - 1.262E-2*T + 7.164E-5*T**2 + 2.006E-6*T**3 - 3.21E-8*T**4) &
      + (9.4742E-5 - 1.2580E-5*T - 6.4885E-8*T**2 + 1.0507E-8*T**3 - 2.0122E-10*T**4)*P &
      + (-3.9064E-7 + 9.1041E-9*T - 1.6002E-10*T**2 + 7.988E-12*T**3)*P**2 &
      + (1.100E-10 + 6.649E-12*T - 3.389E-13*T**2)*P**3

    B = -1.922E-2 - 4.42E-5*T + (7.3637E-5 + 1.7945E-7*T)*P
    D = 1.727E-3 - 7.9836E-6*P

    SoundSpeed = CW + A*S + B*(S**1.5) + D*(S**2)
  END FUNCTION SoundSpeed

END PROGRAM OceanProperties
