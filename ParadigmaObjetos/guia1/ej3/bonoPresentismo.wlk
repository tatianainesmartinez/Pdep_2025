object bonoPresentismoNulo{
    method sueldo(empleado){
        return 0
    }
}

object bonoPresentismoPorFaltas{
    method sueldo(empleado){
        const faltas = empleado.faltas()
        if(faltas == 0){
            return 100
        } else if(faltas ==1){
            return 50
        } else{
            return 0
        }
    }
}

