# 💻 Proyecto Bancario en COBOL - CICS - DB2

Este proyecto es una simulación de un sistema bancario desarrollado en **COBOL** con **CICS** y **DB2** en un entorno mainframe.  
Permite realizar operaciones bancarias básicas como depósito, retiro, consulta de saldo, movimientos y bloqueo de cuenta.  

---

## 📋 Funcionalidades principales
- 🏦 **Menú principal** con acceso a todas las opciones.  
- 🔍 **Consulta de cuenta** (muestra el saldo actual).  
- ➕ **Depósito de dinero** en la cuenta.  
- ➖ **Retiro de dinero** de la cuenta.  
- 📑 **Movimientos** (historial de transacciones realizadas).  
- 🔒 **Bloqueo de cuenta** (para evitar operaciones no autorizadas).  

---

## 🖥️ Pantallas CICS
El sistema se maneja a través de **6 pantallas transaccionales CICS**:

1. Menú  
2. Consulta  
3. Depósito  
4. Retiro  
5. Movimientos  
6. Bloqueo de cuenta  

📂 Las imágenes de las pantallas están disponibles en la carpeta **/imagenes** dentro de este repositorio.  

---

## ⚙️ Tecnologías utilizadas
- **COBOL** – Lenguaje principal del sistema.  
- **CICS** – Entorno transaccional para las pantallas y administración de las aplicaciones.  
- **DB2** – Base de datos relacional para almacenar cuentas y transacciones.  
- **BIND PLAN** – Vinculación de programas COBOL con los paquetes de DB2 para la ejecución de sentencias SQL embebidas.  
- **JCL** – Jobs para compilar y ejecutar los programas en z/OS.  
- **FTP** – Transferencia de los programas desde el PC al mainframe.  
- **Visual Studio Code** – Editor utilizado para el desarrollo local del código.  

---

## 🛠️ Administración en CICS
Dentro de CICS se realizaron las siguientes configuraciones para el correcto funcionamiento de la aplicación:  
- Creación de **listas** y **grupos** de recursos.  
- Definición de **programas, transacciones y pantallas** asociadas.  
- Configuración de los **mapsets** para la interacción usuario-sistema.  

---

## 🚀 Flujo de trabajo
1. Desarrollo los programas **COBOL** en **Visual Studio Code**.  
2. Subo el código al mainframe mediante **FTP**.  
3. Compilo y ejecuto los programas usando **JCL** en z/OS.  
4. Realizo el **BIND PLAN** para vincular los programas COBOL con los paquetes DB2.  
5. Ejecuto las transacciones a través de **CICS**, que interactúa con la base de datos **DB2**.  

---

## 📂 Estructura del repositorio
- `src/` → Código fuente en COBOL.  
- `jcl/` → Jobs para compilación, ejecución y BIND de DB2.  
- `screenshots/` → Imágenes de las pantallas CICS.  
- `README.md` → Documentación del proyecto.  

---

## 🧩 Lo que demuestra este proyecto
- Desarrollo de programas **COBOL** con SQL embebido.  
- Manejo de **CICS**: definición de recursos, grupos y transacciones.  
- Conexión COBOL ↔ DB2 mediante **BIND PLAN**.  
- Ejecución en entornos **mainframe reales** (z/OS).  
- Flujo completo de integración: **VSCode → FTP → Mainframe → JCL → CICS/DB2**.  

---

## 🤝 Contribuciones
Este proyecto es personal y fue creado con fines de **aprendizaje y práctica en mainframe**.  
Cualquier sugerencia o recomendación es bienvenida.  

---

## 📧 Contacto
Si deseas saber más sobre este proyecto o sobre mi experiencia en desarrollo COBOL:  
👉 [Camilo Lopez] - [camilollc98@gmail.com] - [+57 3103582395]
