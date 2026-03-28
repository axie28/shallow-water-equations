subroutine integrate_u(u,v,h,u_new,nx,ny,f,g,dt,dx)

integer, intent(in) :: nx, ny 
real, intent(in) :: g, dt, dx
real, intent(in) :: f
real, intent(in) :: u(nx,ny), v(nx,ny), h(nx,ny)
real, intent(out):: u_new(nx,ny)

integer :: i, j

do j = 2, ny
    do i = 2, nx-1
        u_new(i,j) = u(i,j) + f*dt*v(i,j) - & 
        g*dt*( h(i+1,j) - h(i-1,j) ) / (2.0*dx) ! central difference
    end do
end do

end subroutine integrate_u