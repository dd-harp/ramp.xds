## -----------------------------------------------------------------------------
modular_example <- function(t, y, xds_obj) {
  with(xds_obj,{
      xds_obj = Forcing(t, y, xds_obj)
      xds_obj = Emergence(t, y, xds_obj)
      xds_obj = EggLaying(t, y, xds_obj)
      xds_obj = BloodFeeding(t, y, xds_obj)
      xds_obj = Transmission(t, y, xds_obj)
      xds_obj = Exposure(t, y, xds_obj)
      dL = dLdt(t, y, xds_obj) 
      dXH = dXHdt(t, y, xds_obj) 
      dMY = dMYdt(t, y, xds_obj) 
      dV = dVdt(t, y, xds_obj) 
      return(list(dL, dXH, dMY, dV))
  })
}

