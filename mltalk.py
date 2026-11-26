#An analogue of pytalk.ml -- see that for documentation
import socket
import pycaml
import sys
import os
import time

#Receive exactly n bytes from sock, or None if the connection closed.
def recv_exactly(sock, n):
  chunks = []
  while n > 0:
    data = sock.recv(n)
    if not data:
      return None
    chunks.append(data)
    n -= len(data)
  return b''.join(chunks)

#Build send, poll, close for a connected socket
def make_functions(sock):
  def send(message):
    try:
      sock.sendall(pycaml.marshall(message))
    except OSError:
      print("PY: Connection broken trying to send")
      sock.close()
      sys.exit(2)
  def poll():
    #Ask for four bytes: this is the event size
    header = recv_exactly(sock, 4)
    if header is None:
      sock.close()
      raise EOFError("PY: Connection closed by OCaml")
    datalength = pycaml.int_of_bytes(*header)
    #Now ask for as many as we need
    data = recv_exactly(sock, datalength)
    if data is None:
      sock.close()
      raise EOFError("PY: Connection closed by OCaml")
    return pycaml.unmarshall(data)
  def close():
    print("PY: close() called, closing socket")
    sock.close()
  return (send, poll, close)

#Returns send, poll, close
def establish_connection(port):
  print("PY: Connecting to Caml on port ", str(port))
  sock = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
  sock.connect(('localhost', port))
  print("PY: Connected.")
  return make_functions(sock)

#Create the Ocaml process, returning immediately
def runengine():
  if os.name == 'nt' and os.path.exists('engine.exe'):
    exe = 'engine.exe'
  else:
    exe = './engine'
  os.spawnv(os.P_NOWAIT, exe, (exe, 'findport'))

#Python starts first: run the engine, which writes the port it is listening on
#to the file 'findport', then connect to it.
def pystarts_establish_connection():
  print("PY: pystarts_establish_connection ")
  #Delete any file 'findport'
  try:
    os.remove('findport')
  except OSError:
    pass
  #Run the engine
  runengine()
  #Wait until there is a complete file 'findport' which we can read
  while True:
    try:
      with open('findport', 'rb') as f:
        line = f.readline()
      if line.endswith(b'\n'):
        port = int(line)
        print("PYSTARTS: got port", port)
        return establish_connection(port)
    except (OSError, ValueError):
      pass
    time.sleep(0.05)
