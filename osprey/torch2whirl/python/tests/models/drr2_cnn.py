"""Small deterministic CNN sources for REGION retirement, not new contracts.

FX may describe known module spellings with notes; actual tensor operators,
uses and returned values remain authoritative. DRR2 design:
doc/AI-COMPILER-DSL-REGION-DRR2.md.
"""
import torch


def residual_add(lhs, rhs):
    """Keep the existing exact-shape residual operator in the captured source."""
    return lhs + rhs


torch.fx.wrap("residual_add")


class BasicBlock(torch.nn.Module):
    def __init__(self, projection=False, expose=False):
        """Construct identity/projection families and an optional real extra use."""
        super().__init__()
        channels, stride = (4, 2) if projection else (2, 1)
        self.conv1 = torch.nn.Conv2d(2, channels, 3, stride=stride, padding=1, bias=False)
        self.bn1 = torch.nn.BatchNorm2d(channels)
        self.relu = torch.nn.ReLU()
        self.conv2 = torch.nn.Conv2d(channels, channels, 3, padding=1, bias=False)
        self.bn2 = torch.nn.BatchNorm2d(channels)
        self.downsample = torch.nn.Sequential(
            torch.nn.Conv2d(2, channels, 1, stride=stride, bias=False),
            torch.nn.BatchNorm2d(channels),
        ) if projection else None
        self.expose = expose

    def forward(self, value):
        """Return the block result and, when requested, a live intermediate."""
        middle = self.relu(self.bn1(self.conv1(value)))
        main = self.bn2(self.conv2(middle))
        shortcut = self.downsample(value) if self.downsample is not None else value
        result = self.relu(residual_add(main, shortcut))
        return (result, middle) if self.expose else result


class Bottleneck(torch.nn.Module):
    def __init__(self):
        """Construct a reduction/spatial/expansion chain with projection."""
        super().__init__()
        self.conv1 = torch.nn.Conv2d(2, 1, 1, bias=False)
        self.bn1 = torch.nn.BatchNorm2d(1)
        self.conv2 = torch.nn.Conv2d(1, 1, 3, padding=1, bias=False)
        self.bn2 = torch.nn.BatchNorm2d(1)
        self.conv3 = torch.nn.Conv2d(1, 4, 1, bias=False)
        self.bn3 = torch.nn.BatchNorm2d(4)
        self.downsample = torch.nn.Sequential(torch.nn.Conv2d(2, 4, 1, bias=False), torch.nn.BatchNorm2d(4))
        self.relu = torch.nn.ReLU()

    def forward(self, value):
        """Preserve exact residual operands and the final source activation."""
        main = self.relu(self.bn1(self.conv1(value)))
        main = self.relu(self.bn2(self.conv2(main)))
        main = self.bn3(self.conv3(main))
        return self.relu(residual_add(main, self.downsample(value)))


class OrdinaryUnit(torch.nn.Module):
    def __init__(self):
        """Build a legal CNN that does not promise a residual block pattern."""
        super().__init__()
        self.conv = torch.nn.Conv2d(2, 2, 1, bias=False)
        self.relu = torch.nn.ReLU()

    def forward(self, value):
        """Emit ordinary CNN work without manufacturing a grouping contract."""
        return self.relu(self.conv(value))


class CNNCase(torch.nn.Module):
    def __init__(self, case):
        """Choose source differences explicitly, never through compiler names."""
        super().__init__()
        self.expose = case == "extra-consumer"
        self.path = "renamed_unit" if case == "renamed" else "unit"
        unit = Bottleneck() if case == "bottleneck" else OrdinaryUnit() if case == "ordinary" else BasicBlock(
            projection=case == "projection", expose=self.expose)
        setattr(self, self.path, unit)

    def forward(self, value):
        """Consume an exposed intermediate rather than silently retiring it."""
        result = getattr(self, self.path)(value)
        if self.expose:
            final, middle = result
            return residual_add(final, middle)
        return result


def create_case(case):
    """Build a repeatable eager source fixture under caller-controlled seeds."""
    model = CNNCase(case)
    if case == "nonmatching":
        model.unit = NonmatchingBasicBlock()
    return model.eval()


def create_model():
    """Provide a standalone frontend/openpy identity-block entry."""
    torch.manual_seed(329)
    return create_case("identity")


def open64_sample_inputs():
    """Use a tiny real FP32 input independent of compiler optimization level."""
    return (torch.arange(32, dtype=torch.float32).reshape(1, 2, 4, 4) / 32,)


class NonmatchingBasicBlock(OrdinaryUnit):
    """A legal one-convolution source with misleading familiar class spelling."""


# Source spelling may create a descriptive note; it cannot promise a pattern.
NonmatchingBasicBlock.__name__ = "BasicBlock"
