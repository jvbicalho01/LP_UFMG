class Node:
  def __init__(self):
    self.n = 0
    self.e = ""

class Stack:
  def __init__(self):
    self.head = 0

  def add(self, val):
    new_node = Node()
    new_node.e = val
    if self.head == 0:
        self.head = new_node
    else:
        new_node.n = self.head
        self.head = new_node

  def remove(self):
    if self.head == 0:
        return 0
    else:
        aux = self.head.e
        self.head = self.head.n
        return aux
  
  def isNotEmpty(self):
    return self.head != 0