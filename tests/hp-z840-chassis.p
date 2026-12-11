// Offline module tests. Every board I/O call is mapped to this in-memory fixture.
#define main module_entry
#include <pawnio.inc>

native print(const string[]);

#define io_in_byte fake_in
#define io_out_byte fake_out
#define microsleep fake_sleep
#define get_arch fake_arch
#define get_cpu_vendor fake_vendor
#define pci_config_read_dword fake_pci_read
forward CPUArch:fake_arch();
forward CpuVendor:fake_vendor();
forward NTSTATUS:fake_pci_read(bus, slot, function_index, offset, &value);
forward NTSTATUS:fake_sleep(microseconds);
#include <HPZ840.p>
#undef main

new device[256];
new port[256];
new sim_page;
new sleep_time;
new writes[3];
new failed_floor;
new fail_restore;
new firmware_lock;
new board_id;

CPUArch:fake_arch() { return ARCH_X64; }
CpuVendor:fake_vendor() { return CpuVendor_Intel; }
NTSTATUS:fake_pci_read(bus, slot, function_index, offset, &value) {
    if (bus != 0 || slot != 0x1F || function_index != 0)
        return STATUS_NO_SUCH_DEVICE;
    value = offset == 0 ? 0x8D448086 : board_id;
    return STATUS_SUCCESS;
}

fake_in(address) {
    if (address == PAGE)
        return sim_page;
    return port[address - BASE];
}

fake_out(address, value) {
    if (address == PAGE) {
        sim_page = value;
        return;
    }
    port[address - BASE] = value;
    if (address != MB_GO)
        return;

    if (port[MB_TX - BASE] == 1) {
        new reg = port[MB_DATA - BASE];
        port[MB_DATA - BASE] = (reg == 0x40 && firmware_lock) ? 3 : device[reg];
    } else {
        new reg = port[MB_REGISTER - BASE];
        assert reg >= 0x64 && reg <= 0x66;
        new channel = reg - 0x64;
        writes[channel]++;
        new data = port[MB_DATA - BASE];
        if (reg != failed_floor && !(reg == fail_restore && data == 51)) {
            device[reg] = data;
            device[0x30 + channel] = device[reg];
        }
    }
    port[MB_GO - BASE] = 0;
}

NTSTATUS:fake_sleep(microseconds) {
    sleep_time += microseconds;
    return STATUS_SUCCESS;
}

setup() {
    sim_page = 5;
    sleep_time = failed_floor = fail_restore = firmware_lock = 0;
    board_id = 0x2129103C;
    device[0x3E] = 0x1A;
    device[0x1D] = 0x91;
    device[0x40] = 1;
    for (new i = 0; i < 3; i++) {
        device[0x64 + i] = 51 + i;
        device[0x30 + i] = 51 + i;
        device[0x38 + i] = 204 + i;
        writes[i] = 0;
    }
    for (new i = 0; i < 4; i++) {
        device[0x28 + 2 * i] = 0x48;
        device[0x29 + 2 * i] = 0x12;
    }
}

main() {
    new limits[6], response[10], input[3];
    new scratch[1];

    setup();
    assert NT_SUCCESS(module_entry());
    board_id = 0x212B103C;
    assert module_entry() == STATUS_NO_SUCH_DEVICE;
    print("Board guard passed\n");

    setup();
    assert NT_SUCCESS(ioctl_chassis_limits(scratch, 0, limits, 6));
    assert limits[0] == 51 && limits[2] == 53 && limits[3] == 204 && limits[5] == 206;
    assert sim_page == 5 && writes[0] == 0;
    print("Chassis limits passed\n");

    input[0] = 30;
    input[1] = 0;
    input[2] = 100;
    assert NT_SUCCESS(ioctl_chassis_hold(input, 3, response, 10));
    assert response[0] == 77 && response[1] == 52 && response[2] == 206;
    assert response[3] == 77 && response[5] == 206 && response[6] == 1000 && response[9] == 1000;
    assert writes[0] == 2 && writes[1] == 0 && writes[2] == 2;
    assert device[0x64] == 51 && device[0x65] == 52 && device[0x66] == 53;
    assert sleep_time == 3000000 && sim_page == 5;
    print("Bounded raise, cap and restoration passed\n");

    setup();
    input[0] = 5;
    input[1] = 100;
    input[2] = 40;
    failed_floor = 0x65;
    assert ioctl_chassis_hold(input, 3, response, 10) == STATUS_IO_DEVICE_ERROR;
    assert device[0x64] == 51 && device[0x65] == 52 && device[0x66] == 53;
    assert writes[0] == 0 && writes[2] == 0 && sleep_time == 0 && sim_page == 5;
    print("Rejected write and lower clamp passed\n");

    setup();
    input[0] = 45;
    input[1] = 100;
    input[2] = 40;
    failed_floor = 0x65;
    assert ioctl_chassis_hold(input, 3, response, 10) == STATUS_IO_DEVICE_ERROR;
    assert writes[0] == 2 && writes[2] == 0 && sleep_time == 0;
    assert device[0x64] == 51 && device[0x65] == 52 && device[0x66] == 53 && sim_page == 5;
    print("Partial write rolled back\n");

    setup();
    fail_restore = 0x64;
    assert ioctl_chassis_hold(input, 3, response, 10) == STATUS_DEVICE_HARDWARE_ERROR;
    assert device[0x64] == 115 && device[0x65] == 52 && device[0x66] == 53 && sim_page == 5;

    setup();
    firmware_lock = 1;
    assert ioctl_chassis_hold(input, 3, response, 10) == STATUS_DEVICE_NOT_READY;
    assert writes[0] == 0 && writes[1] == 0 && writes[2] == 0;
    input[0] = 101;
    assert ioctl_chassis_hold(input, 3, response, 10) == STATUS_INVALID_PARAMETER;
    print("HPZ840 simulated lease tests passed\n");
}
