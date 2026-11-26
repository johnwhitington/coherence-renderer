#Marshall and unmarshall data
#
#Strings arriving from OCaml are returned as bytes, since many of them carry
#raw image data. Callers decode those which are known to be text. When
#marshalling, both str (encoded as UTF-8) and bytes are accepted.

#For format, see camlpy.ml
TAG_TUPLE = 0
TAG_UNIT = 1
TAG_INT = 2
TAG_STRING = 3
TAG_BOOL = 4

#Make 4 bytes from an integer
def bytes_of_int(i):
  return bytes([(i >> 24) & 255, (i >> 16) & 255, (i >> 8) & 255, i & 255])

#The inverse
def int_of_bytes(i0, i1, i2, i3):
  return ((i0 << 24) | (i1 << 16) | (i2 << 8) | i3)

def marshall_inner(m, out):
  #bool must be tested before int, since bool is a subclass of int
  if m is None:
    out.append(TAG_UNIT)
  elif isinstance(m, bool):
    out.append(TAG_BOOL)
    out.append(1 if m else 0)
  elif isinstance(m, int):
    out.append(TAG_INT)
    out += bytes_of_int(m)
  elif isinstance(m, (str, bytes, bytearray)):
    if isinstance(m, str):
      m = m.encode('utf-8')
    out.append(TAG_STRING)
    out += bytes_of_int(len(m))
    out += m
  elif isinstance(m, (list, tuple)):
    inner = bytearray()
    for e in m:
      marshall_inner(e, inner)
    out.append(TAG_TUPLE)
    out += bytes_of_int(len(inner))
    out += inner
  else:
    print(m, type(m))
    raise Exception('Invalid Data')

def marshall(m):
  body = bytearray()
  marshall_inner(m, body)
  return bytes(bytes_of_int(len(body)) + body)

#Unmarshall from bytes s at position pos
def unmarshall_inner(s, pos):
  tag = s[pos]
  if tag == TAG_UNIT:
    return (None, pos + 1)
  elif tag == TAG_BOOL:
    return (s[pos + 1] != 0, pos + 2)
  elif tag == TAG_INT:
    return (int_of_bytes(*s[pos + 1:pos + 5]), pos + 5)
  elif tag == TAG_STRING:
    l = int_of_bytes(*s[pos + 1:pos + 5])
    return (bytes(s[pos + 5:pos + 5 + l]), pos + 5 + l)
  elif tag == TAG_TUPLE:
    l = int_of_bytes(*s[pos + 1:pos + 5])
    p = pos + 5
    vals = []
    while p < pos + l + 5:
      val, p = unmarshall_inner(s, p)
      vals.append(val)
    return (vals, p)
  else:
    raise Exception('Invalid data')

#Unmarshall a complete message body (without its 4-byte length header)
def unmarshall(s):
  return(unmarshall_inner(s, 0)[0])
