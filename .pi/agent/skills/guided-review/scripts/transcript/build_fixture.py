"""Build a deterministic git repo with a known diff for the transcript review.

Usage: build_fixture.py <dir> big|small
`big` has layered logic (model, repo, service), a passthrough handler, tests and a lockfile.
`small` changes only docs and a version string, so it has no reviewable logic.
"""
import subprocess
import sys
from pathlib import Path

BASE = {
    "app/models.py": "from dataclasses import dataclass\n\n\n@dataclass\nclass Order:\n    id: int\n    total: int\n",
    "app/repo.py": (
        "from app.models import Order\n\n\nclass OrderRepo:\n    def __init__(self):\n        self.rows = {}\n\n"
        "    def save(self, order: Order) -> Order:\n        self.rows[order.id] = order\n        return order\n\n"
        "    def get(self, order_id: int) -> Order:\n        return self.rows[order_id]\n"
    ),
    "app/service.py": (
        "from app.models import Order\n\n\ndef place_order(repo, order_id: int, total: int) -> Order:\n"
        "    return repo.save(Order(order_id, total))\n"
    ),
    "app/handler.py": "from app.service import place_order\n\n\ndef create(repo, order_id, total):\n    return place_order(repo, order_id, total)\n",
    "tests/test_service.py": (
        "from app.repo import OrderRepo\nfrom app.service import place_order\n\n\n"
        "def test_place_order():\n    assert place_order(OrderRepo(), 1, 100).total == 100\n"
    ),
    "package-lock.json": '{\n  "name": "orders",\n  "version": "1.0.0",\n  "lockfileVersion": 3\n}\n',
    "README.md": "# Orders\n\nA tiny order service.\n\nVersion: 1.0.0\n",
}

BIG = {
    "app/models.py": (
        "from dataclasses import dataclass\n\n\n@dataclass\nclass Order:\n    id: int\n    total: int\n"
        "    discount: int = 0\n\n    @property\n    def net(self) -> int:\n        return self.total - self.discount\n"
    ),
    "app/repo.py": (
        "from app.models import Order\n\n\nclass OrderRepo:\n    def __init__(self):\n        self.rows = {}\n\n"
        "    def save(self, order: Order) -> Order:\n"
        "        if order.discount > order.total:\n            raise ValueError(\"discount exceeds total\")\n"
        "        self.rows[order.id] = order\n        return order\n\n"
        "    def get(self, order_id: int) -> Order:\n        return self.rows[order_id]\n\n"
        "    def find_by_min_net(self, minimum: int) -> list[Order]:\n"
        "        return sorted((o for o in self.rows.values() if o.net >= minimum), key=lambda o: o.id)\n"
    ),
    "app/service.py": (
        "from app.models import Order\n\n\ndef apply_discount(total: int, code: str) -> int:\n"
        "    if code == \"HALF\":\n        return total // 2\n    if code == \"TEN\":\n        return min(total, 10)\n    return 0\n\n\n"
        "def place_order(repo, order_id: int, total: int, code: str = \"\") -> Order:\n"
        "    return repo.save(Order(order_id, total, apply_discount(total, code)))\n"
    ),
    "app/handler.py": (
        "from app.service import place_order\n\n\ndef create(repo, order_id, total):\n    return place_order(repo, order_id, total)\n\n\n"
        "def create_with_discount(repo, order_id, total, code):\n    return place_order(repo, order_id, total, code)\n"
    ),
    "tests/test_service.py": (
        "from app.repo import OrderRepo\nfrom app.service import apply_discount, place_order\n\n\n"
        "def test_place_order():\n    assert place_order(OrderRepo(), 1, 100).total == 100\n\n\n"
        "def test_half_discount():\n    assert apply_discount(100, \"HALF\") == 50\n"
    ),
    "package-lock.json": '{\n  "name": "orders",\n  "version": "1.1.0",\n  "lockfileVersion": 3\n}\n',
}

SMALL = {"README.md": "# Orders\n\nA tiny order service, now documented.\n\nVersion: 1.0.1\n"}


def git(cwd: Path, *argv: str) -> None:
    subprocess.run(["git", "-c", "user.name=fixture", "-c", "user.email=fixture@example.com", *argv],
                   cwd=cwd, check=True, capture_output=True)


def write(root: Path, files: dict) -> None:
    for name, text in files.items():
        path = root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)


def build(root: Path, kind: str) -> None:
    root.mkdir(parents=True, exist_ok=True)
    git(root, "init", "-q", "-b", "main")
    write(root, BASE)
    git(root, "add", "-A")
    git(root, "commit", "-q", "-m", "base")
    git(root, "checkout", "-q", "-b", "feature/discounts")
    write(root, BIG if kind == "big" else SMALL)
    git(root, "add", "-A")
    git(root, "commit", "-q", "-m", "Add discounts" if kind == "big" else "Document the service")


if __name__ == "__main__":
    build(Path(sys.argv[1]), sys.argv[2])
