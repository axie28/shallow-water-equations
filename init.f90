subroutine init(nx,ny,nt,n,dx,dy,g,pi,f,d,u,v,h)
! initial conditions

! declarations
integer, intent(in) :: nx ! total number of grid points in x-direction
integer, intent(in) :: ny ! total number of grid points in y-direction
integer :: i, j

real, intent(in) :: dx ! spatial discretization in meters in x-direction
real, intent(in) :: dy ! spatial discretization in meters in y-direction
real :: kx, ky

real, intent(in) :: g ! gravity
real, intent(in) :: pi 

real, dimension(500,500), intent(in) :: f ! Coriolis
real, dimension(500,500), intent(out) :: d ! total water depth at rest in meters
real, dimension(500,500), intent(out) :: u,v,h ! velocities, perturbed elevation in meters

kx=10*(2*pi)/(nx*dx) 
ky=10*(2*pi)/(ny*dy)

do j = 1, ny
    do i = 1, nx
        d(i,j) = 4000.0 - (4000.0 - 500.0) * &
        (0.5 - 0.5 * tanh( (2.0*pi * &
        (( (i - 0.5*nx)*dx + (j - 0.5*ny) )*dy )) / (2.0*200000.0) ))

        u(i,j)=(-1/(d(i,j)*(kx**2+ky**2))) * & 
        (kx*sqrt(f(i,j)**2+g*d(i,j)*(kx**2+ky**2)) * &
        cos(kx*i*dx+ky*j*dy)+f(i,j)*ky*sin(kx*i*dx+ky*j*dy)) * &
        exp(-((0.2*kx*(i-(0.7*nx))*dx)**2+(0.2*ky*(j-(0.7*ny))*dy)**2))

        v(i,j)=(1/(d(i,j)*(kx**2+ky**2))) * &
        (-ky*sqrt(f(i,j)**2+g*d(i,j) * &
        (kx**2+ky**2)) * &
        cos(kx*i*dx+ky*j*dy)+f(i,j)*kx*sin(kx*i*dx+ky*j*dy)) * &
        exp(-((0.2*kx*(i-(0.7*nx))*dx)**2+(0.2*ky*(j-(0.7*ny))*dy)**2))
        
        h(i,j)=cos(kx*i*dx+ky*j*dy) * &
        exp(-((0.2*kx*(i-(0.7*nx))*dx)**2+(0.2*ky*(j-(0.7*ny))*dy)**2))
    end do
end do

end subroutine init