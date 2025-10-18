object bonoResultadoFijo {
    method sueldo(neto){
        return 80
    }
}

object bonoResultadoNulo {
    method sueldo(neto){
        return 0
    }
}

object bonoResultadoSobreNeto{
    method sueldo(neto){
        return neto * 0.1
    }
}